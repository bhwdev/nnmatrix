//! Encrypted attachments: encrypt every upload (keys cached per mxc URI),
//! decrypt intercepted downloads, and rewrite `url` <-> `file` in message
//! contents. AES-CTR + SHA-256 per the Matrix spec, via matrix-sdk-crypto's
//! AttachmentEncryptor/AttachmentDecryptor.

use std::io::{Cursor, Read as _};
use std::path::Path;
use std::sync::Arc;

use anyhow::Context as _;
use axum::body::Body;
use axum::extract::Request;
use axum::http::header;
use axum::response::Response;
use matrix_sdk_crypto::store::Store;
use matrix_sdk_crypto::{AttachmentDecryptor, AttachmentEncryptor, MediaEncryptionInfo};
use ruma::events::room::EncryptedFile;
use serde::{Deserialize, Serialize};
use serde_json::Value;
use tokio::sync::Mutex;

use crate::crypto::machine;
use crate::error::ProxyError;
use crate::proxy::AppState;
use crate::proxy::intercept::raw_response;
use crate::session::AccountContext;

const MAX_UPLOAD_BYTES: usize = 512 * 1024 * 1024;

/// Where an earlier version kept the keys: a SQLite file of its own beside
/// the crypto store, never encrypted. Moved into the store and deleted when
/// the cache is opened.
const LEGACY_FILE: &str = "media.sqlite";

/// How the names of the crypto store's custom values this cache keeps begin.
const KEY_PREFIX: &str = "io.github.bhwdev.nnmatrix.e2ee.media:";

/// Persistent mxc -> encryption-key cache (survives proxy restarts; without
/// it, previously received encrypted media could no longer be decrypted).
/// Kept among the crypto store's custom values: encrypted with the store
/// when it is (`store_passphrase`), and gone with it. Only the values are
/// encrypted, not their names, which hold the mxc URIs.
pub struct MediaKeyCache {
    store: Store,
    /// Serializes `insert`: reading the known key and storing one are one step.
    insert_lock: Mutex<()>,
}

pub struct MediaEntry {
    pub info: MediaEncryptionInfo,
    pub mimetype: Option<String>,
    pub filename: Option<String>,
}

/// An entry as the crypto store keeps it, in JSON.
#[derive(Serialize, Deserialize)]
struct Stored {
    /// The `MediaEncryptionInfo`, as JSON.
    info: Value,
    mimetype: Option<String>,
    filename: Option<String>,
}

impl MediaKeyCache {
    /// The cache in `store`, the crypto store of the device directory `dir`,
    /// with what an earlier version kept in `dir` moved into it.
    pub async fn open(store: Store, dir: &Path) -> anyhow::Result<Self> {
        let cache = Self {
            store,
            insert_lock: Mutex::new(()),
        };
        let legacy = dir.join(LEGACY_FILE);
        if legacy.is_file() {
            cache.import_legacy(&legacy).await.with_context(|| {
                format!(
                    "failed to move the media keys of {} into the crypto store",
                    legacy.display()
                )
            })?;
        }
        Ok(cache)
    }

    /// Remember the key of `mxc`. The content behind an mxc URI never
    /// changes, and neither does its key: the first one seen stays. Any
    /// member of any room may name any mxc URI in an event of their own,
    /// with a key of their choosing; replacing the key would let them break
    /// media others sent (and an upload of ours, before it is sent).
    /// Seeing the same key again updates the metadata.
    pub async fn insert(
        &self,
        mxc: &str,
        info: &MediaEncryptionInfo,
        mimetype: Option<&str>,
        filename: Option<&str>,
    ) -> anyhow::Result<()> {
        self.insert_json(mxc, serde_json::to_value(info)?, mimetype, filename)
            .await
    }

    /// `insert`, with the key as JSON.
    async fn insert_json(
        &self,
        mxc: &str,
        ours: Value,
        mimetype: Option<&str>,
        filename: Option<&str>,
    ) -> anyhow::Result<()> {
        let key = store_key(mxc);
        let _guard = self.insert_lock.lock().await;
        let entry = match self.read(&key).await? {
            None => Stored {
                info: ours,
                mimetype: mimetype.map(ToOwned::to_owned),
                filename: filename.map(ToOwned::to_owned),
            },
            Some(mut entry) if same_key(&entry.info, &ours) => {
                // Every decryption of the event brings the key again: write
                // only what is new.
                let unchanged = mimetype.is_none_or(|m| entry.mimetype.as_deref() == Some(m))
                    && filename.is_none_or(|f| entry.filename.as_deref() == Some(f));
                if unchanged {
                    return Ok(());
                }
                if let Some(mimetype) = mimetype {
                    entry.mimetype = Some(mimetype.to_owned());
                }
                if let Some(filename) = filename {
                    entry.filename = Some(filename.to_owned());
                }
                entry
            }
            Some(_) => {
                tracing::warn!(%mxc, "ignored another key for media whose key is known");
                return Ok(());
            }
        };
        self.store
            .set_custom_value(&key, serde_json::to_vec(&entry)?)
            .await?;
        Ok(())
    }

    pub async fn get(&self, mxc: &str) -> Option<MediaEntry> {
        let stored = match self.read(&store_key(mxc)).await {
            Ok(stored) => stored?,
            Err(e) => {
                tracing::warn!(%mxc, error = ?e, "failed to read a media key");
                return None;
            }
        };
        Some(MediaEntry {
            info: serde_json::from_value(stored.info).ok()?,
            mimetype: stored.mimetype,
            filename: stored.filename,
        })
    }

    async fn read(&self, key: &str) -> anyhow::Result<Option<Stored>> {
        let Some(bytes) = self.store.get_custom_value(key).await? else {
            return Ok(None);
        };
        Ok(Some(serde_json::from_slice(&bytes)?))
    }

    /// Move the keys of `path`, an earlier version's cache, into the crypto
    /// store, and delete it: it kept them in the clear. The first key of an
    /// mxc wins here too, so moving them again after an interruption (or
    /// after an older version ran in between) loses nothing.
    async fn import_legacy(&self, path: &Path) -> anyhow::Result<()> {
        let mut moved = 0_usize;
        for row in read_legacy(path)? {
            // What `get` could not have read is no key worth keeping.
            let info = serde_json::from_str::<Value>(&row.key_json)
                .ok()
                .filter(|info| MediaEncryptionInfo::deserialize(info).is_ok());
            let Some(info) = info else {
                tracing::warn!(mxc = %row.mxc, "dropped an unreadable media key");
                continue;
            };
            self.insert_json(
                &row.mxc,
                info,
                row.mimetype.as_deref(),
                row.filename.as_deref(),
            )
            .await?;
            moved += 1;
        }
        std::fs::remove_file(path)?;
        for suffix in ["-journal", "-wal", "-shm"] {
            let mut leftover = path.as_os_str().to_owned();
            leftover.push(suffix);
            match std::fs::remove_file(&leftover) {
                Err(e) if e.kind() != std::io::ErrorKind::NotFound => {
                    tracing::warn!(path = ?leftover, error = %e, "failed to delete");
                }
                _ => {}
            }
        }
        tracing::info!(moved, from = %path.display(), "moved the media keys into the crypto store");
        Ok(())
    }
}

/// A row of an earlier version's cache.
struct LegacyRow {
    mxc: String,
    key_json: String,
    mimetype: Option<String>,
    filename: Option<String>,
}

/// The rows of an earlier version's cache. Opened writable, so that SQLite
/// may roll back what a crash left half written.
fn read_legacy(path: &Path) -> anyhow::Result<Vec<LegacyRow>> {
    let connection = rusqlite::Connection::open_with_flags(
        path,
        rusqlite::OpenFlags::SQLITE_OPEN_READ_WRITE | rusqlite::OpenFlags::SQLITE_OPEN_NO_MUTEX,
    )?;
    let has_table: bool = connection.query_row(
        "SELECT EXISTS (SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'media_keys')",
        [],
        |row| row.get(0),
    )?;
    if !has_table {
        return Ok(Vec::new());
    }
    let mut statement =
        connection.prepare("SELECT mxc, key_json, mimetype, filename FROM media_keys")?;
    let rows = statement
        .query_map([], |row| {
            Ok(LegacyRow {
                mxc: row.get(0)?,
                key_json: row.get(1)?,
                mimetype: row.get(2)?,
                filename: row.get(3)?,
            })
        })?
        .collect::<Result<_, _>>()?;
    Ok(rows)
}

fn store_key(mxc: &str) -> String {
    format!("{KEY_PREFIX}{mxc}")
}

/// Whether two `MediaEncryptionInfo`s, as JSON, hold the same key.
fn same_key(stored: &Value, ours: &Value) -> bool {
    ["/key/k", "/iv", "/hashes/sha256"]
        .iter()
        .all(|field| stored.pointer(field) == ours.pointer(field))
}

pub fn encrypt_attachment(data: &[u8]) -> anyhow::Result<(Vec<u8>, MediaEncryptionInfo)> {
    let mut cursor = Cursor::new(data);
    let mut encryptor = AttachmentEncryptor::new(&mut cursor);
    let mut encrypted = Vec::with_capacity(data.len());
    encryptor.read_to_end(&mut encrypted)?;
    Ok((encrypted, encryptor.finish()))
}

pub fn decrypt_attachment(data: &[u8], info: MediaEncryptionInfo) -> anyhow::Result<Vec<u8>> {
    let mut cursor = Cursor::new(data);
    let mut decryptor =
        AttachmentDecryptor::new(&mut cursor, info).context("bad media encryption info")?;
    let mut decrypted = Vec::with_capacity(data.len());
    decryptor
        .read_to_end(&mut decrypted)
        .context("media decryption failed (hash mismatch?)")?;
    Ok(decrypted)
}

/// Intercept POST /_matrix/media/*/upload: encrypt the payload, upload the
/// ciphertext (as octet-stream, without the filename), remember the key.
pub async fn handle_upload(
    state: &AppState,
    ctx: Arc<AccountContext>,
    req: Request,
) -> Result<Response, ProxyError> {
    let query = req.uri().query().unwrap_or_default();
    let filename = query.split('&').find_map(|kv| {
        kv.strip_prefix("filename=").map(|v| {
            percent_encoding::percent_decode_str(v)
                .decode_utf8_lossy()
                .into_owned()
        })
    });
    let content_type = req
        .headers()
        .get(header::CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
        .map(ToOwned::to_owned);

    let body = axum::body::to_bytes(req.into_body(), MAX_UPLOAD_BYTES)
        .await
        .map_err(|e| ProxyError::BadRequest(format!("failed to read upload: {e}")))?;

    let (encrypted, info) = encrypt_attachment(&body).map_err(ProxyError::Internal)?;

    // Upload ciphertext: opaque content type, no filename (metadata hygiene).
    let upstream_resp = state
        .upstream()
        .http
        .post(state.upstream().url("/_matrix/media/v3/upload"))
        .bearer_auth(&ctx.token)
        .header(header::CONTENT_TYPE, "application/octet-stream")
        .body(encrypted)
        .send()
        .await?;
    let status = upstream_resp.status();
    let bytes = upstream_resp.bytes().await?;

    if status.is_success()
        && let Some(mxc) = serde_json::from_slice::<Value>(&bytes).ok().and_then(|v| {
            v.get("content_uri")
                .and_then(|u| u.as_str())
                .map(ToOwned::to_owned)
        })
    {
        ctx.media
            .insert(&mxc, &info, content_type.as_deref(), filename.as_deref())
            .await
            .map_err(ProxyError::Internal)?;
        tracing::info!(%mxc, "uploaded encrypted attachment");
    }
    raw_response(
        status.as_u16(),
        Some(header::HeaderValue::from_static("application/json")),
        bytes.to_vec(),
    )
}

/// Intercept media downloads (both the authenticated client/v1 path and the
/// legacy tokenless path nnmatrix uses for avatars): decrypt when the mxc is in
/// the key cache, otherwise relay the plaintext bytes.
pub async fn handle_download(
    state: &AppState,
    ctx: Arc<AccountContext>,
    server: String,
    media_id: String,
) -> Result<Response, ProxyError> {
    let mxc = format!("mxc://{server}/{media_id}");
    let entry = ctx.media.get(&mxc).await;

    // Always fetch via the authenticated endpoint using our upstream token:
    // it works for both plaintext and encrypted media, including when the
    // client's own request arrived tokenless (legacy avatar path).
    let path = format!(
        "/_matrix/client/v1/media/download/{}/{}",
        machine::enc(&server),
        machine::enc(&media_id)
    );
    let upstream_resp = state
        .upstream()
        .http
        .get(state.upstream().url(&path))
        .bearer_auth(&ctx.token)
        .send()
        .await?;
    let status = upstream_resp.status();
    let upstream_ct = upstream_resp.headers().get(header::CONTENT_TYPE).cloned();
    let bytes = upstream_resp.bytes().await?;

    let Some(entry) = entry else {
        return raw_response(status.as_u16(), upstream_ct, bytes.to_vec());
    };
    if !status.is_success() {
        return raw_response(status.as_u16(), upstream_ct, bytes.to_vec());
    }

    let decrypted = decrypt_attachment(&bytes, entry.info).map_err(ProxyError::Internal)?;
    let content_type = entry
        .mimetype
        .as_deref()
        .and_then(|m| header::HeaderValue::from_str(m).ok())
        .unwrap_or(header::HeaderValue::from_static("application/octet-stream"));

    let disposition = content_disposition(
        content_type.to_str().unwrap_or_default(),
        entry.filename.as_deref(),
    );
    Response::builder()
        .status(200)
        .header(header::CONTENT_TYPE, content_type)
        .header(header::CONTENT_DISPOSITION, disposition)
        .body(Body::from(decrypted))
        .map_err(|e| ProxyError::Internal(e.into()))
}

/// The types a browser may show in place, as Synapse has them (its
/// `INLINE_CONTENT_TYPES`): nothing that runs code. Whatever else a sender
/// labelled their attachment is offered as a download.
const INLINE_CONTENT_TYPES: &[&str] = &[
    "text/css",
    "text/plain",
    "text/csv",
    "application/json",
    "application/ld+json",
    "image/jpeg",
    "image/gif",
    "image/png",
    "image/apng",
    "image/webp",
    "image/avif",
    "video/mp4",
    "video/webm",
    "video/ogg",
    "video/quicktime",
    "audio/mp4",
    "audio/webm",
    "audio/aac",
    "audio/mpeg",
    "audio/ogg",
    "audio/wave",
    "audio/wav",
    "audio/x-wav",
    "audio/x-pn-wav",
    "audio/flac",
    "audio/x-flac",
];

/// Content-Disposition for a decrypted attachment: inline only for
/// harmless types, and the sender's file name, if any, made safe to quote.
fn content_disposition(content_type: &str, filename: Option<&str>) -> header::HeaderValue {
    let essence = content_type
        .split(';')
        .next()
        .unwrap_or_default()
        .trim()
        .to_ascii_lowercase();
    let kind = if INLINE_CONTENT_TYPES.contains(&essence.as_str()) {
        "inline"
    } else {
        "attachment"
    };
    let filename: Option<String> = filename.map(|name| {
        name.chars()
            .map(|c| match c {
                '"' | '\\' => '_',
                c if c.is_ascii_graphic() || c == ' ' => c,
                _ => '_',
            })
            .collect()
    });
    let value = match filename {
        Some(name) if !name.trim().is_empty() => format!("{kind}; filename=\"{name}\""),
        _ => kind.to_owned(),
    };
    header::HeaderValue::from_str(&value).unwrap_or(header::HeaderValue::from_static("attachment"))
}

/// Outgoing content rewrite for encrypted rooms: turn `url` into an
/// `EncryptedFile`-shaped `file` object using the cached upload key.
pub async fn rewrite_content_for_encrypted_room(ctx: &AccountContext, content: &mut Value) {
    let Some(mxc) = content
        .get("url")
        .and_then(|v| v.as_str())
        .map(ToOwned::to_owned)
    else {
        return;
    };
    let Some(entry) = ctx.media.get(&mxc).await else {
        // Plaintext upload (e.g. from before the proxy); nothing we can do.
        return;
    };
    let Ok(mut file) = serde_json::to_value(&entry.info) else {
        return;
    };
    file["url"] = mxc.into();
    let content_obj = match content.as_object_mut() {
        Some(o) => o,
        None => return,
    };
    content_obj.remove("url");
    content_obj.insert("file".into(), file);
    // Make sure the mimetype survives (nnmatrix may not set info at all).
    if let Some(mimetype) = &entry.mimetype {
        let info = content_obj
            .entry("info")
            .or_insert_with(|| serde_json::json!({}));
        if let Some(info) = info.as_object_mut() {
            info.entry("mimetype".to_owned())
                .or_insert_with(|| mimetype.clone().into());
        }
    }
}

/// Incoming content rewrite after decryption: harvest keys from `file` /
/// `info.thumbnail_file` and expose plain `url`s so nnmatrix's media rendering
/// works unchanged (downloads come back through handle_download).
pub async fn harvest_and_rewrite_decrypted(ctx: &AccountContext, event: &mut Value) {
    let Some(content) = event.get_mut("content").and_then(Value::as_object_mut) else {
        return;
    };

    let filename_hint = content
        .get("body")
        .and_then(|v| v.as_str())
        .map(ToOwned::to_owned);
    let mimetype_hint = content
        .get("info")
        .and_then(|i| i.get("mimetype"))
        .and_then(|v| v.as_str())
        .map(ToOwned::to_owned);

    if let Some(file_value) = content.get("file").cloned()
        && let Some(url) = harvest_file(
            ctx,
            file_value,
            mimetype_hint.as_deref(),
            filename_hint.as_deref(),
        )
        .await
    {
        content.remove("file");
        content.insert("url".into(), url.into());
    }

    if let Some(info) = content.get_mut("info").and_then(Value::as_object_mut)
        && let Some(thumb_value) = info.get("thumbnail_file").cloned()
    {
        let thumb_mime = info
            .get("thumbnail_info")
            .and_then(|i| i.get("mimetype"))
            .and_then(|v| v.as_str())
            .map(ToOwned::to_owned);
        if let Some(url) = harvest_file(ctx, thumb_value, thumb_mime.as_deref(), None).await {
            info.remove("thumbnail_file");
            info.insert("thumbnail_url".into(), url.into());
        }
    }
}

async fn harvest_file(
    ctx: &AccountContext,
    file_value: Value,
    mimetype: Option<&str>,
    filename: Option<&str>,
) -> Option<String> {
    let file: EncryptedFile = serde_json::from_value(file_value).ok()?;
    let url = file.url.to_string();
    let info = MediaEncryptionInfo::from(file);
    if let Err(e) = ctx.media.insert(&url, &info, mimetype, filename).await {
        tracing::warn!(%url, error = ?e, "failed to cache media key");
        return None;
    }
    Some(url)
}

/// Fix-up for sending previously-uploaded (thus encrypted) media into an
/// UNencrypted room: download + decrypt + re-upload as plaintext, and point
/// the content at the new mxc.
pub async fn reupload_plaintext_if_needed(
    state: &AppState,
    ctx: &Arc<AccountContext>,
    content: &mut Value,
) -> anyhow::Result<()> {
    reupload_field_plaintext(state, ctx, content, "url").await
}

/// If FIELD of OBJECT names media the proxy encrypted, upload it again in
/// the clear and name that instead: for media that goes where it is not
/// encrypted (an unencrypted room, an avatar).
pub async fn reupload_field_plaintext(
    state: &AppState,
    ctx: &Arc<AccountContext>,
    object: &mut Value,
    field: &str,
) -> anyhow::Result<()> {
    let Some(mxc) = object
        .get(field)
        .and_then(|v| v.as_str())
        .map(ToOwned::to_owned)
    else {
        return Ok(());
    };
    let Some(entry) = ctx.media.get(&mxc).await else {
        return Ok(());
    };

    let (server, media_id) = mxc
        .strip_prefix("mxc://")
        .and_then(|rest| rest.split_once('/'))
        .context("malformed mxc URI")?;
    let path = format!(
        "/_matrix/client/v1/media/download/{}/{}",
        machine::enc(server),
        machine::enc(media_id)
    );
    let resp = state
        .upstream()
        .http
        .get(state.upstream().url(&path))
        .bearer_auth(&ctx.token)
        .send()
        .await?;
    anyhow::ensure!(resp.status().is_success(), "download for re-upload failed");
    let encrypted = resp.bytes().await?;
    let plaintext = decrypt_attachment(&encrypted, entry.info)?;

    let mut upload_url = state.upstream().url("/_matrix/media/v3/upload");
    if let Some(filename) = &entry.filename {
        upload_url
            .query_pairs_mut()
            .append_pair("filename", filename);
    }
    let resp = state
        .upstream()
        .http
        .post(upload_url)
        .bearer_auth(&ctx.token)
        .header(
            header::CONTENT_TYPE,
            entry
                .mimetype
                .as_deref()
                .unwrap_or("application/octet-stream"),
        )
        .body(plaintext)
        .send()
        .await?;
    anyhow::ensure!(resp.status().is_success(), "plaintext re-upload failed");
    let body: Value = resp.json().await?;
    let new_mxc = body
        .get("content_uri")
        .and_then(|v| v.as_str())
        .context("upload response missing content_uri")?;

    tracing::info!(old = %mxc, new = %new_mxc, field, "re-uploaded media as plaintext");
    object[field] = new_mxc.into();
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The media key cache of a device whose crypto store is in `dir`,
    /// encrypted with `passphrase` if there is one.
    async fn cache_in(dir: &Path, passphrase: Option<&str>) -> MediaKeyCache {
        let store = matrix_sdk_sqlite::SqliteCryptoStore::open(dir, passphrase)
            .await
            .unwrap();
        let olm = matrix_sdk_crypto::OlmMachineBuilder::new(
            ruma::user_id!("@me:example.org"),
            ruma::device_id!("DEVICE"),
        )
        .with_crypto_store(Arc::new(store))
        .build()
        .await
        .unwrap();
        MediaKeyCache::open(olm.store().clone(), dir).await.unwrap()
    }

    /// A cache as an earlier version left it, holding `rows`
    /// (mxc, key JSON, mimetype, filename).
    fn legacy_cache(path: &Path, rows: &[(&str, &str, Option<&str>, Option<&str>)]) {
        let connection = rusqlite::Connection::open(path).unwrap();
        connection
            .execute_batch(
                "CREATE TABLE IF NOT EXISTS media_keys (
                    mxc TEXT PRIMARY KEY,
                    key_json TEXT NOT NULL,
                    mimetype TEXT,
                    filename TEXT
                );",
            )
            .unwrap();
        for row in rows {
            connection
                .execute(
                    "INSERT INTO media_keys VALUES (?1, ?2, ?3, ?4)",
                    rusqlite::params![row.0, row.1, row.2, row.3],
                )
                .unwrap();
        }
    }

    #[test]
    fn attachment_round_trip() {
        let data = b"hello encrypted world".to_vec();
        let (encrypted, info) = encrypt_attachment(&data).unwrap();
        assert_ne!(encrypted, data);
        let decrypted = decrypt_attachment(&encrypted, info).unwrap();
        assert_eq!(decrypted, data);
    }

    #[tokio::test]
    async fn cache_round_trip() {
        let dir = tempfile::tempdir().unwrap();
        let cache = cache_in(dir.path(), None).await;

        let (_, info) = encrypt_attachment(b"data").unwrap();
        cache
            .insert(
                "mxc://example.org/abc",
                &info,
                Some("image/png"),
                Some("cat.png"),
            )
            .await
            .unwrap();

        let entry = cache.get("mxc://example.org/abc").await.unwrap();
        assert_eq!(entry.mimetype.as_deref(), Some("image/png"));
        assert_eq!(entry.filename.as_deref(), Some("cat.png"));
        assert!(cache.get("mxc://example.org/missing").await.is_none());
    }

    #[test]
    fn tampered_or_mismatched_attachments_are_rejected() {
        let data = b"hello encrypted world".to_vec();
        let (encrypted, info) = encrypt_attachment(&data).unwrap();
        // MediaEncryptionInfo is not Clone; round-trip it like the cache does.
        let info_json = serde_json::to_string(&info).unwrap();
        let info = || serde_json::from_str::<MediaEncryptionInfo>(&info_json).unwrap();

        // One flipped bit of ciphertext fails the SHA-256 check instead of
        // yielding silently corrupted plaintext.
        let mut tampered = encrypted.clone();
        tampered[0] ^= 1;
        assert!(decrypt_attachment(&tampered, info()).is_err());
        // So does truncation ...
        assert!(decrypt_attachment(&encrypted[..encrypted.len() - 1], info()).is_err());
        // ... and decrypting with another file's key.
        let (_, other_info) = encrypt_attachment(b"something else").unwrap();
        assert!(decrypt_attachment(&encrypted, other_info).is_err());
    }

    #[test]
    fn attachments_of_any_size_round_trip() {
        for size in [0usize, 1, 15, 16, 17, 4096, 1 << 20] {
            let data: Vec<u8> = (0..size).map(|i| (i % 251) as u8).collect();
            let (encrypted, info) = encrypt_attachment(&data).unwrap();
            // AES-CTR: no padding, so ciphertext length reveals exact size.
            assert_eq!(encrypted.len(), size);
            assert_eq!(
                decrypt_attachment(&encrypted, info).unwrap(),
                data,
                "size {size}"
            );
        }
    }

    #[test]
    fn each_upload_gets_a_fresh_key() {
        let (first, first_info) = encrypt_attachment(b"same bytes").unwrap();
        let (second, second_info) = encrypt_attachment(b"same bytes").unwrap();
        assert_ne!(first, second);
        assert_ne!(
            serde_json::to_value(&first_info).unwrap()["key"]["k"],
            serde_json::to_value(&second_info).unwrap()["key"]["k"]
        );
    }

    #[tokio::test]
    async fn cache_persists_and_overwrites() {
        let dir = tempfile::tempdir().unwrap();
        let (encrypted, info) = encrypt_attachment(b"data").unwrap();
        {
            let cache = cache_in(dir.path(), None).await;
            cache
                .insert("mxc://example.org/abc", &info, None, None)
                .await
                .unwrap();
            // Seeing the same mxc again (say, with better metadata) fills
            // it in.
            cache
                .insert(
                    "mxc://example.org/abc",
                    &info,
                    Some("text/plain"),
                    Some("a.txt"),
                )
                .await
                .unwrap();
        }

        // A proxy restart must not lose the keys: without them, media
        // received earlier could never be decrypted again.
        let cache = cache_in(dir.path(), None).await;
        let entry = cache.get("mxc://example.org/abc").await.unwrap();
        assert_eq!(entry.mimetype.as_deref(), Some("text/plain"));
        assert_eq!(entry.filename.as_deref(), Some("a.txt"));
        assert_eq!(decrypt_attachment(&encrypted, entry.info).unwrap(), b"data");
        assert!(!dir.path().join(LEGACY_FILE).exists());
    }

    #[tokio::test]
    async fn a_known_media_key_is_never_replaced() {
        let dir = tempfile::tempdir().unwrap();
        let cache = cache_in(dir.path(), None).await;
        let (encrypted, info) = encrypt_attachment(b"alice's photo").unwrap();
        let info_json = serde_json::to_string(&info).unwrap();
        cache
            .insert("mxc://example.org/abc", &info, Some("image/png"), None)
            .await
            .unwrap();
        // Mallory names the same mxc with a key of her own.
        let (_, mallorys) = encrypt_attachment(b"something else").unwrap();
        cache
            .insert(
                "mxc://example.org/abc",
                &mallorys,
                Some("text/html"),
                Some("x.html"),
            )
            .await
            .unwrap();
        let entry = cache.get("mxc://example.org/abc").await.unwrap();
        assert_eq!(entry.mimetype.as_deref(), Some("image/png"));
        assert_eq!(entry.filename, None);
        assert_eq!(
            decrypt_attachment(&encrypted, entry.info).unwrap(),
            b"alice's photo"
        );
        // The same key again (a forward, say) may fill in a file name.
        let info: MediaEncryptionInfo = serde_json::from_str(&info_json).unwrap();
        cache
            .insert("mxc://example.org/abc", &info, None, Some("photo.png"))
            .await
            .unwrap();
        let entry = cache.get("mxc://example.org/abc").await.unwrap();
        assert_eq!(entry.mimetype.as_deref(), Some("image/png"));
        assert_eq!(entry.filename.as_deref(), Some("photo.png"));
    }

    #[tokio::test]
    async fn an_earlier_versions_cache_moves_into_the_crypto_store() {
        let dir = tempfile::tempdir().unwrap();
        let legacy = dir.path().join(LEGACY_FILE);
        let (encrypted, info) = encrypt_attachment(b"an old photo").unwrap();
        let info_json = serde_json::to_string(&info).unwrap();
        legacy_cache(
            &legacy,
            &[
                (
                    "mxc://example.org/old",
                    &info_json,
                    Some("image/png"),
                    Some("old.png"),
                ),
                ("mxc://example.org/broken", "not a key", None, None),
            ],
        );

        let cache = cache_in(dir.path(), None).await;
        assert!(!legacy.exists(), "the plaintext keys are deleted");
        let entry = cache.get("mxc://example.org/old").await.unwrap();
        assert_eq!(entry.mimetype.as_deref(), Some("image/png"));
        assert_eq!(entry.filename.as_deref(), Some("old.png"));
        assert_eq!(
            decrypt_attachment(&encrypted, entry.info).unwrap(),
            b"an old photo"
        );
        assert!(cache.get("mxc://example.org/broken").await.is_none());
        drop(cache);

        // Moved again (interrupted before the file was deleted, or an older
        // version wrote it anew): the key already in the store wins, the
        // same key fills in metadata, new mxcs come along.
        let (_, mallorys) = encrypt_attachment(b"something else").unwrap();
        let (_, newer) = encrypt_attachment(b"a newer photo").unwrap();
        legacy_cache(
            &legacy,
            &[
                (
                    "mxc://example.org/old",
                    &serde_json::to_string(&mallorys).unwrap(),
                    Some("text/html"),
                    Some("x.html"),
                ),
                (
                    "mxc://example.org/newer",
                    &serde_json::to_string(&newer).unwrap(),
                    None,
                    None,
                ),
            ],
        );
        let cache = cache_in(dir.path(), None).await;
        assert!(!legacy.exists());
        let entry = cache.get("mxc://example.org/old").await.unwrap();
        assert_eq!(entry.filename.as_deref(), Some("old.png"));
        assert_eq!(
            decrypt_attachment(&encrypted, entry.info).unwrap(),
            b"an old photo"
        );
        assert!(cache.get("mxc://example.org/newer").await.is_some());
    }

    #[tokio::test]
    async fn media_keys_are_encrypted_with_the_crypto_store() {
        let dir = tempfile::tempdir().unwrap();
        let (_, info) = encrypt_attachment(b"data").unwrap();
        let key = serde_json::to_value(&info).unwrap()["key"]["k"]
            .as_str()
            .unwrap()
            .to_owned();
        {
            let cache = cache_in(dir.path(), Some("passphrase")).await;
            cache
                .insert(
                    "mxc://example.org/abc",
                    &info,
                    Some("image/png"),
                    Some("holiday-at-the-lake.png"),
                )
                .await
                .unwrap();
            // Neither the key nor the metadata is anywhere on disk in the
            // clear (the database, its WAL, anything else in the directory).
            // Looked for while the store is open: once it is dropped, its
            // connections close on background threads, and the last one to
            // close checkpoints the WAL into the database and deletes it (and
            // the -shm) under a scan running meanwhile. A checkpoint only
            // copies what is already in the WAL, so this misses nothing.
            for file in std::fs::read_dir(dir.path()).unwrap() {
                let path = file.unwrap().path();
                let bytes = std::fs::read(&path).unwrap();
                for secret in [key.as_str(), "holiday-at-the-lake.png"] {
                    assert!(
                        !bytes
                            .windows(secret.len())
                            .any(|window| window == secret.as_bytes()),
                        "{secret} is in {} in the clear",
                        path.display()
                    );
                }
            }
        }
        // And the store opened with it gives them back.
        let cache = cache_in(dir.path(), Some("passphrase")).await;
        let entry = cache.get("mxc://example.org/abc").await.unwrap();
        assert_eq!(entry.filename.as_deref(), Some("holiday-at-the-lake.png"));
    }

    #[test]
    fn only_harmless_types_are_shown_in_place() {
        let value = |content_type, filename| {
            content_disposition(content_type, filename)
                .to_str()
                .unwrap()
                .to_owned()
        };
        assert_eq!(
            value("image/png", Some("cat.png")),
            "inline; filename=\"cat.png\""
        );
        assert_eq!(value("Text/Plain; charset=utf-8", None), "inline");
        for active in [
            "text/html",
            "image/svg+xml",
            "application/xhtml+xml",
            "application/pdf",
        ] {
            assert!(value(active, None).starts_with("attachment"), "{active}");
        }
        // A file name cannot break out of its quotes or the header.
        assert_eq!(
            value("text/html", Some("a\"; filename=evil.html\r\nX: y")),
            "attachment; filename=\"a_; filename=evil.html__X: y\""
        );
        assert_eq!(
            value("image/png", Some("ü.png")),
            "inline; filename=\"_.png\""
        );
    }

    #[test]
    fn encrypted_room_content_rewrite_shape() {
        // MediaEncryptionInfo must serialize to the spec `file` object minus url.
        let (_, info) = encrypt_attachment(b"data").unwrap();
        let value = serde_json::to_value(&info).unwrap();
        assert_eq!(value["v"], "v2");
        assert!(value["key"]["k"].is_string());
        assert!(value["iv"].is_string());
        assert!(value["hashes"]["sha256"].is_string());
    }
}
