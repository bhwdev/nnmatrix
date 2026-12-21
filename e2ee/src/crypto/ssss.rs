//! Bootstrap this device from the user's existing secret storage (SSSS),
//! mirroring matrix-sdk's `SecretStore::import_secrets()` flow
//! (crates/matrix-sdk/src/encryption/secret_storage/secret_store.rs) over the
//! proxy's own HTTP plumbing.

use anyhow::Context as _;
use matrix_sdk_crypto::secret_storage::{AesHmacSha2EncryptedData, SecretStorageKey};
use matrix_sdk_crypto::store::types::CrossSigningKeyExport;
use ruma::api::client::keys::get_keys::v3::Response as KeysQueryResponse;
use ruma::events::EventContentFromType as _;
use ruma::events::secret::request::SecretName;
use ruma::events::secret_storage::key::SecretStorageKeyEventContent;

use crate::crypto::{MAX_PBKDF2_ROUNDS, backup, machine};
use crate::session::AccountContext;

#[derive(Debug, serde::Serialize)]
pub struct BootstrapReport {
    /// Which private cross-signing keys the device holds now, as the
    /// machine says after the import (not merely which secret storage
    /// had).
    pub imported_master_key: bool,
    pub imported_self_signing_key: bool,
    pub imported_user_signing_key: bool,
    pub own_device_signed: bool,
    pub backup: backup::BackupRestoreReport,
    /// Why the backup could not be restored, when cross-signing could be:
    /// the device is cross-signed either way.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub backup_error: Option<String>,
}

/// Fetch a global account-data event's content; None on 404.
pub async fn fetch_account_data(
    ctx: &AccountContext,
    event_type: &str,
) -> anyhow::Result<Option<serde_json::Value>> {
    let path = format!(
        "/_matrix/client/v3/user/{}/account_data/{}",
        machine::enc(ctx.user_id.as_str()),
        machine::enc(event_type)
    );
    let (status, body) = ctx
        .upstream
        .json_request(reqwest::Method::GET, &path, &ctx.token, None)
        .await?;
    if status == reqwest::StatusCode::NOT_FOUND {
        return Ok(None);
    }
    if !status.is_success() {
        anyhow::bail!("fetching account data {event_type} failed: {status} {body}");
    }
    Ok(Some(body))
}

/// Open the default secret store: fetch the default key description and
/// validate the user-supplied recovery key (or passphrase) against it.
/// Mirrors `SecretStorage::open_secret_store`.
async fn open_secret_storage_key(
    ctx: &AccountContext,
    recovery_key: &str,
) -> anyhow::Result<SecretStorageKey> {
    let default_key = fetch_account_data(ctx, "m.secret_storage.default_key")
        .await?
        .context("no m.secret_storage.default_key account data: secret storage is not set up")?;
    let key_id = default_key
        .get("key")
        .and_then(|v| v.as_str())
        .context("malformed m.secret_storage.default_key content")?
        .to_owned();

    let event_type = format!("m.secret_storage.key.{key_id}");
    let key_content = fetch_account_data(ctx, &event_type)
        .await?
        .with_context(|| format!("missing account data {event_type}"))?;

    let raw = serde_json::value::to_raw_value(&key_content)?;
    let content = SecretStorageKeyEventContent::from_parts(&event_type, &raw)
        .context("malformed secret storage key description")?;

    if let Some(opened) = open_as_recovery_key_only(recovery_key, &content) {
        return opened;
    }
    // A passphrase goes through PBKDF2, as many rounds as the account data
    // says (within the cap): not on the threads that serve the client.
    let recovery_key = recovery_key.to_owned();
    tokio::task::spawn_blocking(move || SecretStorageKey::from_account_data(&recovery_key, content))
        .await?
        .context("recovery key/passphrase does not match the secret storage key")
}

/// Open the key from a recovery key alone, without PBKDF2, when the key
/// description asks for more rounds than `MAX_PBKDF2_ROUNDS`; None when it
/// does not. The count is the account data's: the homeserver's, or that of
/// anyone holding an access token. matrix-sdk-crypto derives with whatever
/// it says, up to 2^32 rounds, and does so even on a recovery key, which it
/// tries second.
fn open_as_recovery_key_only(
    input: &str,
    content: &SecretStorageKeyEventContent,
) -> Option<anyhow::Result<SecretStorageKey>> {
    let rounds = u64::from(content.passphrase.as_ref()?.iterations);
    if rounds <= u64::from(MAX_PBKDF2_ROUNDS) {
        return None;
    }
    let mut content = content.clone();
    content.passphrase = None;
    Some(
        SecretStorageKey::from_account_data(input, content).with_context(|| {
            format!(
                "the recovery key does not match the secret storage key (a passphrase cannot \
                 be used here: secret storage asks for {rounds} key derivation rounds, more \
                 than the {MAX_PBKDF2_ROUNDS} nnmatrix-e2ee computes)"
            )
        }),
    )
}

/// Fetch and decrypt one SSSS secret. Mirrors `SecretStore::get_secret`.
async fn get_secret(
    ctx: &AccountContext,
    key: &SecretStorageKey,
    secret_name: &SecretName,
) -> anyhow::Result<Option<String>> {
    let Some(content) = fetch_account_data(ctx, secret_name.as_str()).await? else {
        return Ok(None);
    };
    let Some(encrypted) = content
        .pointer(&format!("/encrypted/{}", key.key_id()))
        .cloned()
    else {
        tracing::warn!(
            secret = secret_name.as_str(),
            "secret exists but is not encrypted with the default key"
        );
        return Ok(None);
    };
    let data: AesHmacSha2EncryptedData = serde_json::from_value(encrypted)
        .with_context(|| format!("malformed encrypted data for {secret_name}"))?;
    let decrypted = key
        .decrypt(&data, secret_name)
        .with_context(|| format!("MAC check failed decrypting {secret_name}"))?;
    Ok(Some(String::from_utf8(decrypted).with_context(|| {
        format!("secret {secret_name} is not valid UTF-8")
    })?))
}

/// Run a /keys/query for our own user and feed the response to the machine,
/// so the public cross-signing identity is known/refreshed.
pub(crate) async fn query_own_keys(ctx: &AccountContext) -> anyhow::Result<()> {
    let (request_id, request) = ctx.olm.query_keys_for_users([ctx.user_id.as_ref()]);
    let body = serde_json::json!({ "device_keys": request.device_keys });
    let (status, response_body) = ctx
        .upstream
        .json_request(
            reqwest::Method::POST,
            "/_matrix/client/v3/keys/query",
            &ctx.token,
            Some(&body),
        )
        .await?;
    if !status.is_success() {
        anyhow::bail!("keys/query failed: {status} {response_body}");
    }
    let response: KeysQueryResponse = machine::parse_response(&response_body)?;
    ctx.olm.mark_request_as_sent(&request_id, &response).await?;
    Ok(())
}

/// The full bootstrap: decrypt cross-signing secrets + backup key from SSSS,
/// import them, self-sign this device, and restore room keys from the backup.
pub async fn bootstrap(
    ctx: &AccountContext,
    recovery_key: &str,
) -> anyhow::Result<BootstrapReport> {
    let key = open_secret_storage_key(ctx, recovery_key).await?;
    tracing::info!(key_id = key.key_id(), "opened secret storage");

    let export = CrossSigningKeyExport {
        master_key: get_secret(ctx, &key, &SecretName::CrossSigningMasterKey).await?,
        self_signing_key: get_secret(ctx, &key, &SecretName::CrossSigningSelfSigningKey).await?,
        user_signing_key: get_secret(ctx, &key, &SecretName::CrossSigningUserSigningKey).await?,
    };
    // The machine compares the private keys against the server-side public
    // identity before importing, so make sure it is present first.
    query_own_keys(ctx).await?;

    let status = ctx
        .olm
        .import_cross_signing_keys(export)
        .await
        .context("importing cross-signing keys failed (do they match the server identity?)")?;
    tracing::info!(?status, "imported cross-signing keys");

    let mut own_device_signed = false;
    if status.has_self_signing {
        let device = ctx
            .olm
            .get_device(&ctx.user_id, &ctx.device_id, None)
            .await?
            .context("own device not found in store")?;
        let signature_upload = device
            .verify()
            .await
            .context("self-signing device failed")?;
        let (status_code, response_body) = ctx
            .upstream
            .json_request(
                reqwest::Method::POST,
                "/_matrix/client/v3/keys/signatures/upload",
                &ctx.token,
                Some(&serde_json::to_value(&signature_upload.signed_keys)?),
            )
            .await?;
        if !status_code.is_success() {
            anyhow::bail!("signature upload failed: {status_code} {response_body}");
        }
        // Refresh so the new signature is reflected in our own device record.
        query_own_keys(ctx).await?;
        own_device_signed = true;
        tracing::info!("own device is now cross-signed");
    }

    // Cross-signing is done and stays done: a backup that fails is
    // reported next to it, not instead of it.
    let backup = async {
        match get_secret(ctx, &key, &SecretName::RecoveryKey).await? {
            Some(secret) => backup::restore_from_backup(ctx, &secret).await,
            None => {
                tracing::info!("no m.megolm_backup.v1 secret in secret storage");
                Ok(backup::BackupRestoreReport::default())
            }
        }
    }
    .await;
    let (backup, backup_error) = match backup {
        Ok(report) => (report, None),
        Err(e) => {
            tracing::warn!(error = ?e, "restoring the key backup failed");
            (
                backup::BackupRestoreReport::default(),
                Some(format!("{e:#}")),
            )
        }
    };

    machine::pump(ctx).await;

    Ok(BootstrapReport {
        imported_master_key: status.has_master,
        imported_self_signing_key: status.has_self_signing,
        imported_user_signing_key: status.has_user_signing,
        own_device_signed,
        backup,
        backup_error,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use ruma::events::secret_storage::key::PassPhrase;

    fn description(key: &SecretStorageKey, rounds: Option<u64>) -> SecretStorageKeyEventContent {
        let mut content = key.event_content().clone();
        content.passphrase =
            rounds.map(|rounds| PassPhrase::new("salt".to_owned(), rounds.try_into().unwrap()));
        content
    }

    #[test]
    fn modest_passphrase_rounds_are_left_to_the_sdk() {
        let key = SecretStorageKey::new();
        for rounds in [None, Some(500_000), Some(u64::from(MAX_PBKDF2_ROUNDS))] {
            assert!(
                open_as_recovery_key_only(&key.to_base58(), &description(&key, rounds)).is_none()
            );
        }
    }

    #[test]
    fn excessive_passphrase_rounds_take_a_recovery_key_only() {
        let key = SecretStorageKey::new();
        let content = description(&key, Some(u64::from(u32::MAX)));

        // Without deriving anything: this would take hours otherwise.
        let opened = open_as_recovery_key_only(&key.to_base58(), &content)
            .expect("refused the passphrase path")
            .expect("the recovery key opens it");
        assert_eq!(opened.key_id(), key.key_id());

        let error = open_as_recovery_key_only("a passphrase", &content)
            .unwrap()
            .unwrap_err();
        let message = format!("{error:#}");
        assert!(
            message.contains("4294967295 key derivation rounds"),
            "{message}"
        );
        assert!(message.contains("recovery key"), "{message}");

        // A recovery key for another secret storage key fails the same way.
        let other = SecretStorageKey::new().to_base58();
        assert!(
            open_as_recovery_key_only(&other, &content)
                .unwrap()
                .is_err()
        );
    }
}
