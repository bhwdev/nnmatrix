//! Recovery: set up (or replace) what lets the user's other and future
//! devices read their encrypted history: cross-signing (created if the
//! account has none), a key backup, and secret storage (SSSS) holding the
//! private keys of both under a new recovery key. Also turning it off.
//! Mirrors the parts of matrix-sdk's `Recovery::enable` and
//! `Recovery::disable` (crates/matrix-sdk/src/encryption/recovery/mod.rs)
//! over the proxy's own HTTP plumbing.

use anyhow::Context as _;
use matrix_sdk_crypto::secret_storage::SecretStorageKey;
use matrix_sdk_crypto::store::types::BackupDecryptionKey;
use ruma::events::secret::request::SecretName;
use serde_json::{Value, json};

use crate::crypto::{backup, machine, ssss};
use crate::session::AccountContext;

/// What the account and this device have of recovery.
#[derive(Debug, serde::Serialize)]
pub struct RecoveryState {
    /// The account has a cross-signing identity (on the homeserver).
    pub identity: bool,
    /// This device holds the identity's three private keys.
    pub private_keys: bool,
    /// The account has a default secret storage key (a recovery key).
    pub secret_storage: bool,
    /// The homeserver's current key backup version, if any.
    pub server_backup: Option<String>,
    /// This device holds the decryption key of that backup.
    pub backup_key: bool,
}

/// What `enable` did.
#[derive(Debug, serde::Serialize)]
pub struct RecoveryReport {
    /// The new recovery key: the user must keep it.
    pub recovery_key: String,
    pub created_cross_signing: bool,
    pub created_backup: bool,
    pub backup_version: String,
}

/// The outcome of `enable`: done, or the homeserver's user-interactive
/// authentication answer (401) to pass on to the client, which asks the
/// user and calls again with `auth`.
pub enum Enabled {
    Done(RecoveryReport),
    NeedsAuth(Value),
}

/// Whether the homeserver has a cross-signing identity for the user.
async fn server_has_identity(ctx: &AccountContext) -> anyhow::Result<bool> {
    let body = json!({ "device_keys": { ctx.user_id.as_str(): [] } });
    let (status, response) = ctx
        .upstream
        .json_request(
            reqwest::Method::POST,
            "/_matrix/client/v3/keys/query",
            &ctx.token,
            Some(&body),
        )
        .await?;
    if !status.is_success() {
        anyhow::bail!("keys/query failed: {status} {response}");
    }
    Ok(response["master_keys"]
        .get(ctx.user_id.as_str())
        .is_some_and(|key| !key.is_null()))
}

pub async fn state(ctx: &AccountContext) -> anyhow::Result<RecoveryState> {
    ssss::query_own_keys(ctx).await?;
    let identity = server_has_identity(ctx).await?;
    let status = ctx.olm.cross_signing_status().await;
    let default_key = ssss::fetch_account_data(ctx, "m.secret_storage.default_key").await?;
    let server_backup = backup::current_backup_version(ctx).await?;
    let backup_key = match &server_backup {
        Some(info) => held_backup_key(ctx, info).await?.is_some(),
        None => false,
    };
    Ok(RecoveryState {
        identity,
        private_keys: status.is_complete(),
        secret_storage: default_key
            .as_ref()
            .and_then(|content| content.get("key"))
            .is_some_and(Value::is_string),
        server_backup: server_backup.map(|info| info.version),
        backup_key,
    })
}

/// The backup decryption key this device holds for the backup `info`
/// describes, if it holds the right one.
async fn held_backup_key(
    ctx: &AccountContext,
    info: &backup::BackupVersionInfo,
) -> anyhow::Result<Option<BackupDecryptionKey>> {
    let stored = ctx.olm.backup_machine().get_backup_keys().await?;
    let info = backup::backup_info(info)?;
    Ok(stored
        .decryption_key
        .filter(|key| key.backup_key_matches(&info)))
}

/// Set up recovery, or replace the recovery key.
///
/// Cross-signing is created if the account has none (the homeserver may ask
/// for authentication: `auth`, from the client); if it has one, this device
/// must hold its private keys. The current key backup is kept if this device
/// holds its key; otherwise a new one is made, but only with `reset_backup`
/// when there is one already (its keys would be out of this recovery's
/// reach). Secret storage gets a new default key, the recovery key returned,
/// holding the cross-signing keys and the backup key.
pub async fn enable(
    ctx: &AccountContext,
    auth: Option<Value>,
    reset_backup: bool,
) -> anyhow::Result<Enabled> {
    let _guard = ctx.backup_lock.lock().await;
    ssss::query_own_keys(ctx).await?;

    let mut created_cross_signing = false;
    // What the homeserver has decides: a first attempt the homeserver asked
    // to authenticate left keys in the store that it never took.
    if server_has_identity(ctx).await? {
        if !ctx.olm.cross_signing_status().await.is_complete() {
            anyhow::bail!(
                "the account has cross-signing keys this device does not hold: verify this \
                 device from another of yours, or join the identity with the recovery key, first"
            );
        }
    } else {
        match create_cross_signing(ctx, auth).await? {
            Some(needs_auth) => return Ok(Enabled::NeedsAuth(needs_auth)),
            None => created_cross_signing = true,
        }
    }

    let (decryption_key, backup_version, created_backup) =
        match backup::current_backup_version(ctx).await? {
            Some(info) => match held_backup_key(ctx, &info).await? {
                Some(key) => (key, info.version, false),
                None if reset_backup => {
                    let (key, version) = create_backup(ctx).await?;
                    (key, version, true)
                }
                None => anyhow::bail!(
                    "the account has a key backup (version {}) whose key this device does not \
                     hold: join it with the recovery key first, or reset the backup (the \
                     messages only it holds keys for could no longer be read)",
                    info.version
                ),
            },
            None => {
                let (key, version) = create_backup(ctx).await?;
                (key, version, true)
            }
        };

    let secret_storage_key = SecretStorageKey::new();
    store_secrets(ctx, &secret_storage_key, &decryption_key).await?;
    tracing::info!(
        key_id = secret_storage_key.key_id(),
        backup_version,
        created_cross_signing,
        created_backup,
        "recovery set up"
    );

    machine::pump(ctx).await;
    Ok(Enabled::Done(RecoveryReport {
        recovery_key: secret_storage_key.to_base58(),
        created_cross_signing,
        created_backup,
        backup_version,
    }))
}

/// Create the account's cross-signing identity and sign this device with it.
/// Returns the homeserver's authentication answer, if it asks for one.
async fn create_cross_signing(
    ctx: &AccountContext,
    auth: Option<Value>,
) -> anyhow::Result<Option<Value>> {
    // Kept in the store: asked again (after authenticating), the machine
    // uploads the same keys.
    let requests = ctx.olm.bootstrap_cross_signing(false).await?;
    if let Some(upload) = &requests.upload_keys_req {
        machine::send_and_mark(ctx, upload).await?;
    }
    let keys = &requests.upload_signing_keys_req;
    let mut body = json!({
        "master_key": keys.master_key,
        "self_signing_key": keys.self_signing_key,
        "user_signing_key": keys.user_signing_key,
    });
    if let Some(auth) = auth {
        body["auth"] = auth;
    }
    let (status, response) = ctx
        .upstream
        .json_request(
            reqwest::Method::POST,
            "/_matrix/client/v3/keys/device_signing/upload",
            &ctx.token,
            Some(&body),
        )
        .await?;
    if status == reqwest::StatusCode::UNAUTHORIZED && response.get("flows").is_some() {
        return Ok(Some(response));
    }
    if !status.is_success() {
        anyhow::bail!("uploading the cross-signing keys failed: {status} {response}");
    }
    let (status, response) = ctx
        .upstream
        .json_request(
            reqwest::Method::POST,
            "/_matrix/client/v3/keys/signatures/upload",
            &ctx.token,
            Some(&serde_json::to_value(
                &requests.upload_signatures_req.signed_keys,
            )?),
        )
        .await?;
    if !status.is_success() {
        anyhow::bail!("uploading this device's signature failed: {status} {response}");
    }
    ssss::query_own_keys(ctx).await?;
    tracing::info!("created the account's cross-signing identity");
    Ok(None)
}

/// Create a new key backup version on the homeserver and back up to it.
async fn create_backup(ctx: &AccountContext) -> anyhow::Result<(BackupDecryptionKey, String)> {
    let decryption_key = BackupDecryptionKey::new();
    let mut info = decryption_key.to_backup_info();
    let backups = ctx.olm.backup_machine();
    backups
        .sign_backup(&mut info)
        .await
        .context("signing the backup")?;
    let (status, response) = ctx
        .upstream
        .json_request(
            reqwest::Method::POST,
            "/_matrix/client/v3/room_keys/version",
            &ctx.token,
            Some(&serde_json::to_value(&info)?),
        )
        .await?;
    if !status.is_success() {
        anyhow::bail!("creating the key backup failed: {status} {response}");
    }
    let version = response["version"]
        .as_str()
        .context("the homeserver gave the new key backup no version")?
        .to_owned();
    backups.disable_backup().await?;
    let public_key = decryption_key.megolm_v1_public_key();
    public_key.set_version(version.clone());
    backups
        .save_decryption_key(Some(decryption_key.clone()), Some(version.clone()))
        .await?;
    backups.enable_backup_v1(public_key).await?;
    tracing::info!(version, "created a key backup");
    Ok((decryption_key, version))
}

/// Put account data `event_type` with `content`.
async fn put_account_data(
    ctx: &AccountContext,
    event_type: &str,
    content: &Value,
) -> anyhow::Result<()> {
    let path = format!(
        "/_matrix/client/v3/user/{}/account_data/{}",
        machine::enc(ctx.user_id.as_str()),
        machine::enc(event_type)
    );
    let (status, response) = ctx
        .upstream
        .json_request(reqwest::Method::PUT, &path, &ctx.token, Some(content))
        .await?;
    if !status.is_success() {
        anyhow::bail!("setting account data {event_type} failed: {status} {response}");
    }
    Ok(())
}

/// Store the cross-signing keys and the backup key in secret storage under
/// `key`, and make `key` the default: the recovery key opens them then.
async fn store_secrets(
    ctx: &AccountContext,
    key: &SecretStorageKey,
    backup_key: &BackupDecryptionKey,
) -> anyhow::Result<()> {
    let key_id = key.key_id().to_owned();
    put_account_data(
        ctx,
        &format!("m.secret_storage.key.{key_id}"),
        &serde_json::to_value(key.event_content())?,
    )
    .await?;
    let mut cross_signing = ctx
        .olm
        .export_cross_signing_keys()
        .await?
        .context("the cross-signing keys could not be exported")?;
    for (name, secret) in [
        // Taken, not copied: the export wipes what it still holds when dropped.
        (
            SecretName::CrossSigningMasterKey,
            std::mem::take(&mut cross_signing.master_key),
        ),
        (
            SecretName::CrossSigningSelfSigningKey,
            std::mem::take(&mut cross_signing.self_signing_key),
        ),
        (
            SecretName::CrossSigningUserSigningKey,
            std::mem::take(&mut cross_signing.user_signing_key),
        ),
        (SecretName::RecoveryKey, Some(backup_key.to_base64())),
    ] {
        let secret = secret.with_context(|| format!("no {name} to store"))?;
        let encrypted = key.encrypt(secret.into_bytes(), &name);
        // Only the new key: the old recovery key opens nothing any more.
        put_account_data(
            ctx,
            name.as_str(),
            &json!({ "encrypted": { &key_id: encrypted } }),
        )
        .await?;
    }
    // Last: until now, the previous default key still opened everything.
    put_account_data(
        ctx,
        "m.secret_storage.default_key",
        &json!({ "key": key_id }),
    )
    .await
}

/// Turn recovery off: delete the key backup, stop backing up, and unset the
/// default secret storage key. Cross-signing stays.
pub async fn disable(ctx: &AccountContext) -> anyhow::Result<Option<String>> {
    let _guard = ctx.backup_lock.lock().await;
    let deleted = match backup::current_backup_version(ctx).await? {
        Some(info) => {
            let path = format!(
                "/_matrix/client/v3/room_keys/version/{}",
                machine::enc(&info.version)
            );
            let (status, response) = ctx
                .upstream
                .json_request(reqwest::Method::DELETE, &path, &ctx.token, None)
                .await?;
            if !status.is_success() {
                anyhow::bail!("deleting the key backup failed: {status} {response}");
            }
            Some(info.version)
        }
        None => None,
    };
    ctx.olm.backup_machine().disable_backup().await?;
    put_account_data(ctx, "m.secret_storage.default_key", &json!({})).await?;
    tracing::info!(deleted_backup = ?deleted, "recovery turned off");
    Ok(deleted)
}
