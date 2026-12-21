//! Room-key backup: enable from a decryption key (recovered from SSSS, or
//! sent by another of the user's devices) and restore all backed-up room
//! keys. Mirrors matrix-sdk's `Backups::maybe_enable_backups` and
//! `handle_downloaded_room_keys` (crates/matrix-sdk/src/encryption/backups/mod.rs).

use anyhow::Context as _;
use matrix_sdk_crypto::olm::ExportedRoomKey;
use matrix_sdk_crypto::store::types::BackupDecryptionKey;
use matrix_sdk_crypto::types::RoomKeyBackupInfo;
use ruma::api::client::backup::get_backup_keys;
use ruma::events::secret::request::SecretName;

use crate::session::AccountContext;

#[derive(Debug, Default, serde::Serialize)]
pub struct BackupRestoreReport {
    pub backup_version: Option<String>,
    pub enabled: bool,
    pub total_keys_in_backup: usize,
    pub imported_keys: usize,
}

#[derive(Debug, serde::Deserialize)]
pub(crate) struct BackupVersionInfo {
    pub version: String,
    algorithm: String,
    auth_data: serde_json::Value,
}

/// Fetch the current backup version from the server; None if no backup exists.
pub(crate) async fn current_backup_version(
    ctx: &AccountContext,
) -> anyhow::Result<Option<BackupVersionInfo>> {
    let (status, body) = ctx
        .upstream
        .json_request(
            reqwest::Method::GET,
            "/_matrix/client/v3/room_keys/version",
            &ctx.token,
            None,
        )
        .await?;
    if status == reqwest::StatusCode::NOT_FOUND {
        return Ok(None);
    }
    if !status.is_success() {
        anyhow::bail!("room_keys/version failed: {status} {body}");
    }
    Ok(Some(
        serde_json::from_value(body).context("malformed room_keys/version response")?,
    ))
}

pub(crate) fn backup_info(version_info: &BackupVersionInfo) -> anyhow::Result<RoomKeyBackupInfo> {
    serde_json::from_value(serde_json::json!({
        "algorithm": version_info.algorithm,
        "auth_data": version_info.auth_data,
    }))
    .context("malformed backup auth_data")
}

/// Enable backups with the recovered decryption key and download + import all
/// room keys.
pub async fn restore_from_backup(
    ctx: &AccountContext,
    backup_secret_base64: &str,
) -> anyhow::Result<BackupRestoreReport> {
    let decryption_key = BackupDecryptionKey::from_base64(backup_secret_base64)
        .context("m.megolm_backup.v1 secret is not a valid backup key")?;

    let _guard = ctx.backup_lock.lock().await;
    let Some(version_info) = current_backup_version(ctx).await? else {
        tracing::warn!("a backup decryption key exists but the server has no backup version");
        return Ok(BackupRestoreReport::default());
    };

    if !decryption_key.backup_key_matches(&backup_info(&version_info)?) {
        anyhow::bail!(
            "the recovered backup key does not match the active server-side backup \
             (version {}); was the backup reset after the recovery key was created?",
            version_info.version
        );
    }
    restore_with(ctx, decryption_key, version_info).await
}

/// Back up to the backup this device was backing up to before the proxy
/// restarted: matrix-sdk-crypto keeps which one only in memory. Only if it
/// is still the account's current backup, and the saved key is its key.
/// Errors are logged.
pub async fn resume(ctx: &AccountContext) {
    let resumed = async {
        let backups = ctx.olm.backup_machine();
        if backups.enabled().await {
            return Ok(None);
        }
        let stored = backups.get_backup_keys().await?;
        let (Some(key), Some(version)) = (stored.decryption_key, stored.backup_version) else {
            return Ok(None);
        };
        let _guard = ctx.backup_lock.lock().await;
        let Some(current) = current_backup_version(ctx).await? else {
            return Ok(None);
        };
        if current.version != version || !key.backup_key_matches(&backup_info(&current)?) {
            tracing::info!(
                saved = version,
                current = current.version,
                "the saved backup key is not the current backup's: not backing up"
            );
            return Ok(None);
        }
        let public_key = key.megolm_v1_public_key();
        public_key.set_version(version.clone());
        backups.enable_backup_v1(public_key).await?;
        anyhow::Ok(Some(version))
    }
    .await;
    match resumed {
        Ok(Some(version)) => tracing::info!(version, "backing up room keys again"),
        Ok(None) => {}
        Err(e) => tracing::warn!(error = ?e, "could not resume backing up room keys"),
    }
}

/// Take up a backup key another of the user's devices sent: after an
/// emoji verification, matrix-sdk-crypto asks the user's other devices for
/// the secrets this one lacks. It imports the cross-signing keys itself,
/// but leaves the backup key (`m.megolm_backup.v1`) in its secret inbox
/// for the application to check against the server's current backup. If
/// one matches, enable the backup and restore from it, as `ctl bootstrap`
/// does. The inbox is emptied either way, unless the homeserver could not
/// be asked which backup is current: then the next sync bringing to-device
/// events tries again. A download that fails after the backup is enabled
/// (the key saved, new keys backed up) is not retried: `ctl bootstrap`
/// restores the history then. Errors are logged.
pub async fn take_up_sent_key(ctx: &AccountContext) {
    match take_up_sent_key_inner(ctx).await {
        Ok(Some(report)) => {
            tracing::info!(
                version = report.backup_version.as_deref().unwrap_or_default(),
                imported = report.imported_keys,
                "took up the backup key another device sent; backup enabled and restored"
            );
            // The restore may have brought keys for placeholders the
            // client is showing.
            ctx.repairs.note_bulk_import();
        }
        Ok(None) => {}
        Err(e) => tracing::warn!(error = ?e, "taking up a sent backup key failed"),
    }
}

async fn take_up_sent_key_inner(
    ctx: &AccountContext,
) -> anyhow::Result<Option<BackupRestoreReport>> {
    let store = ctx.olm.store();
    let secrets = store
        .get_secrets_from_inbox(&SecretName::RecoveryKey)
        .await?;
    if secrets.is_empty() {
        return Ok(None);
    }
    let _guard = ctx.backup_lock.lock().await;
    let Some(version_info) = current_backup_version(ctx).await? else {
        tracing::info!("another device sent a backup key, but the account has no key backup");
        store
            .delete_secrets_from_inbox(&SecretName::RecoveryKey)
            .await?;
        return Ok(None);
    };
    let info = backup_info(&version_info)?;
    let matching = secrets
        .iter()
        .filter_map(|secret| BackupDecryptionKey::from_base64(secret.as_str()).ok())
        .find(|key| key.backup_key_matches(&info));
    store
        .delete_secrets_from_inbox(&SecretName::RecoveryKey)
        .await?;
    let Some(decryption_key) = matching else {
        tracing::warn!(
            version = %version_info.version,
            "another device sent a backup key that does not match the account's key backup"
        );
        return Ok(None);
    };
    let stored = ctx.olm.backup_machine().get_backup_keys().await?;
    if stored.decryption_key.is_some()
        && stored.backup_version.as_deref() == Some(version_info.version.as_str())
    {
        // `ctl bootstrap` got there first.
        return Ok(None);
    }
    restore_with(ctx, decryption_key, version_info)
        .await
        .map(Some)
}

/// Enable the backup `version_info` describes with `decryption_key`, which
/// matches it, then download and import all of its room keys. The caller
/// holds `backup_lock`.
async fn restore_with(
    ctx: &AccountContext,
    decryption_key: BackupDecryptionKey,
    version_info: BackupVersionInfo,
) -> anyhow::Result<BackupRestoreReport> {
    let backup_machine = ctx.olm.backup_machine();
    let stored = backup_machine.get_backup_keys().await?;
    let already_enabled = stored.backup_version.as_deref() == Some(version_info.version.as_str());

    if !already_enabled {
        // Reset any previous backup association, then persist key + version
        // and enable, exactly like matrix-sdk's maybe_enable_backups.
        backup_machine.disable_backup().await?;
        let backup_key = decryption_key.megolm_v1_public_key();
        backup_key.set_version(version_info.version.clone());
        backup_machine
            .save_decryption_key(
                Some(decryption_key.clone()),
                Some(version_info.version.clone()),
            )
            .await?;
        backup_machine.enable_backup_v1(backup_key).await?;
        tracing::info!(version = %version_info.version, "backup enabled");
    }

    // Download the whole backup. Not paginated per spec; fine at personal scale.
    let path = format!(
        "/_matrix/client/v3/room_keys/keys?version={}",
        crate::crypto::machine::enc(&version_info.version)
    );
    let (status, body) = ctx
        .upstream
        .json_request(reqwest::Method::GET, &path, &ctx.token, None)
        .await?;
    if !status.is_success() {
        anyhow::bail!("downloading room keys failed: {status} {body}");
    }
    let downloaded: get_backup_keys::v3::Response = crate::crypto::machine::parse_response(&body)
        .context("malformed room_keys/keys response")?;

    // Decrypt each session and import, mirroring handle_downloaded_room_keys.
    let mut total = 0usize;
    let mut decrypted_room_keys = Vec::new();
    for (room_id, room_keys) in downloaded.rooms {
        for (session_id, room_key) in room_keys.sessions {
            total += 1;
            let room_key = match room_key.deserialize() {
                Ok(k) => k,
                Err(e) => {
                    tracing::warn!(%session_id, error = ?e, "undeserializable backed-up room key");
                    continue;
                }
            };
            match decryption_key.decrypt_session_data(room_key.session_data) {
                Ok(k) => decrypted_room_keys.push(ExportedRoomKey::from_backed_up_room_key(
                    room_id.clone(),
                    session_id,
                    k,
                )),
                Err(e) => {
                    tracing::warn!(%session_id, error = ?e, "could not decrypt backed-up room key");
                }
            }
        }
    }

    let result = ctx
        .olm
        .store()
        .import_room_keys(decrypted_room_keys, Some(&version_info.version), |_, _| {})
        .await
        .context("importing room keys failed")?;
    tracing::info!(
        imported = result.imported_count,
        total,
        "restored room keys from backup"
    );

    Ok(BackupRestoreReport {
        backup_version: Some(version_info.version),
        enabled: true,
        total_keys_in_backup: total,
        imported_keys: result.imported_count,
    })
}
