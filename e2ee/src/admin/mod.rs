pub mod ctl;
pub mod debug;
pub mod diagnose;
pub mod verify;

use std::sync::Arc;

use axum::Json;
use axum::extract::Request;
use axum::http::{StatusCode, header};
use axum::response::{IntoResponse, Response};

use crate::error::ProxyError;
use crate::proxy::AppState;
use crate::session::AccountContext;

fn json_error(status: StatusCode, message: impl std::fmt::Display) -> Response {
    (
        status,
        Json(serde_json::json!({"error": message.to_string()})),
    )
        .into_response()
}

/// Is this admin route open without the admin token? Only the one that
/// says what is listening: Emacs probes it to tell this proxy from whatever
/// else might hold the port, and does not know the token.
fn is_public(method: &axum::http::Method, sub: &str) -> bool {
    method == axum::http::Method::GET && sub.trim_end_matches('/') == "version"
}

/// Name, version and pid; asked with a `nonce`, also the proof that this
/// proxy can read its token file (see `secret::version_proof`).
fn version(state: &AppState, query: &std::collections::HashMap<String, String>) -> Response {
    let mut answer = serde_json::json!({
        "name": env!("CARGO_PKG_NAME"),
        "version": env!("CARGO_PKG_VERSION"),
        "pid": std::process::id(),
    });
    if let Some(nonce) = query.get("nonce") {
        if !crate::secret::valid_nonce(nonce) {
            return json_error(
                StatusCode::BAD_REQUEST,
                "nonce must be 16 to 128 hex digits",
            );
        }
        answer["proof"] =
            crate::secret::version_proof(&state.admin_token, state.reached_at, nonce).into();
    }
    Json(answer).into_response()
}

/// Handle a request under /_nnmatrix/.
pub async fn handle(state: &AppState, sub: &str, req: Request) -> Result<Response, ProxyError> {
    // Programs talk to the admin API; browsers have no business there, and
    // the token aside, a web page could make them send requests (CSRF).
    if req.headers().contains_key(header::ORIGIN) {
        return Ok(json_error(
            StatusCode::FORBIDDEN,
            "the admin API does not answer browsers",
        ));
    }
    if is_public(req.method(), sub) {
        return Ok(version(state, &parse_query(req.uri().query())));
    }
    let authorized = req
        .headers()
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "))
        .is_some_and(|t| crate::secret::same_secret(t.as_bytes(), state.admin_token.as_bytes()));
    if !authorized {
        return Ok(json_error(
            StatusCode::UNAUTHORIZED,
            format!(
                "missing or invalid admin token (the config's admin_token, or else {} as the \
                 proxy wrote it at start-up)",
                crate::secret::token_file(&state.config.store_dir).display()
            ),
        ));
    }

    let method = req.method().clone();
    let query = parse_query(req.uri().query());
    let parts: Vec<&str> = sub.split('/').filter(|s| !s.is_empty()).collect();
    match (method.as_str(), parts.as_slice()) {
        ("GET", ["status"]) => status(state).await,
        ("GET", ["homeservers"]) => Ok(Json(
            serde_json::json!({ "homeservers": state.homeservers.list() }),
        )
        .into_response()),
        ("POST", ["homeservers"]) => {
            let body = read_json_body(req).await?;
            let Some(homeserver) = body["homeserver"].as_str() else {
                return Ok(json_error(StatusCode::BAD_REQUEST, "missing homeserver"));
            };
            match state.homeservers.add(homeserver) {
                Ok(_) => Ok(
                    Json(serde_json::json!({ "homeservers": state.homeservers.list() }))
                        .into_response(),
                ),
                Err(e) => Ok(json_error(StatusCode::BAD_REQUEST, format!("{e:#}"))),
            }
        }
        ("POST", ["forget"]) => {
            let body = read_json_body(req).await?;
            forget(state, &body).await
        }
        ("GET", ["recovery"]) => {
            let (ctx, _) = match verify_target(state, &query).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            Ok(match crate::crypto::recovery::state(&ctx).await {
                Ok(state) => Json(state).into_response(),
                Err(e) => json_error(StatusCode::BAD_GATEWAY, format!("{e:#}")),
            })
        }
        ("POST", ["recovery", "enable"]) => {
            let body = read_json_body(req).await?;
            let (ctx, _) = match verify_target(state, &json_params(&body)).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            let auth = body.get("auth").cloned().filter(|auth| !auth.is_null());
            let reset_backup = body.get("reset_backup").and_then(|v| v.as_bool()) == Some(true);
            use crate::crypto::recovery::Enabled;
            Ok(
                match crate::crypto::recovery::enable(&ctx, auth, reset_backup).await {
                    Ok(Enabled::Done(report)) => Json(report).into_response(),
                    // The homeserver's own answer: the client authenticates and asks again.
                    Ok(Enabled::NeedsAuth(answer)) => {
                        (StatusCode::UNAUTHORIZED, Json(answer)).into_response()
                    }
                    Err(e) => json_error(StatusCode::CONFLICT, format!("{e:#}")),
                },
            )
        }
        ("POST", ["recovery", "disable"]) => {
            let body = read_json_body(req).await?;
            let (ctx, _) = match verify_target(state, &json_params(&body)).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            Ok(match crate::crypto::recovery::disable(&ctx).await {
                Ok(deleted) => {
                    Json(serde_json::json!({ "deleted_backup": deleted })).into_response()
                }
                Err(e) => json_error(StatusCode::CONFLICT, format!("{e:#}")),
            })
        }
        ("POST", ["bootstrap"]) => {
            let body = read_json_body(req).await?;
            bootstrap(state, body).await
        }
        ("POST", ["keys", "export"]) => {
            let body = read_json_body(req).await?;
            keys_export(state, body).await
        }
        ("POST", ["keys", "import"]) => {
            let body = read_json_body(req).await?;
            keys_import(state, body).await
        }
        ("GET", ["verify"]) => {
            let (ctx, with_user) = match verify_target(state, &query).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            Ok(Json(crate::crypto::verify::list(&ctx, &with_user).await).into_response())
        }
        ("POST", ["verify", "start"]) => {
            let body = read_json_body(req).await?;
            let params = json_params(&body);
            let (ctx, _) = match verify_target(state, &params).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            let Some(device_id) = params.get("device_id").cloned() else {
                return Ok(json_error(StatusCode::BAD_REQUEST, "missing device_id"));
            };
            verify_result(crate::crypto::verify::start(&ctx, &device_id).await)
        }
        ("GET", ["verify", flow]) => {
            let flow = (*flow).to_owned();
            let (ctx, with_user) = match verify_target(state, &query).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            verify_result(crate::crypto::verify::show(&ctx, &with_user, &flow).await)
        }
        ("POST", ["verify", flow, action]) => {
            let flow = (*flow).to_owned();
            let action = (*action).to_owned();
            let body = read_json_body(req).await?;
            let params = json_params(&body);
            let (ctx, with_user) = match verify_target(state, &params).await {
                Ok(t) => t,
                Err(response) => return Ok(*response),
            };
            use crate::crypto::verify;
            let result = match action.as_str() {
                "advance" => {
                    let start_sas = body.get("start_sas").and_then(|v| v.as_bool()) == Some(true);
                    verify::advance(&ctx, &with_user, &flow, start_sas).await
                }
                "mismatch" => verify::mismatch(&ctx, &with_user, &flow).await,
                "accept" => verify::accept(&ctx, &with_user, &flow).await,
                "start-sas" => verify::start_sas(&ctx, &with_user, &flow).await,
                "sas-accept" => verify::sas_accept(&ctx, &with_user, &flow).await,
                "confirm" => verify::confirm(&ctx, &with_user, &flow).await,
                "cancel" => verify::cancel(&ctx, &with_user, &flow).await,
                _ => {
                    return Ok(json_error(
                        StatusCode::NOT_FOUND,
                        format!("unknown verify action: {action}"),
                    ));
                }
            };
            verify_result(result)
        }
        (_, ["debug", rest @ ..]) => {
            let rest: Vec<String> = rest.iter().map(|segment| decode(segment)).collect();
            let rest: Vec<&str> = rest.iter().map(String::as_str).collect();
            let body = if method == "POST" {
                read_json_body(req).await?
            } else {
                serde_json::Value::Null
            };
            debug(state, method.as_str(), &rest, &query, &body).await
        }
        _ => Ok(json_error(
            StatusCode::NOT_FOUND,
            format!("unknown admin route: {method} {sub}"),
        )),
    }
}

fn decode(segment: &str) -> String {
    percent_encoding::percent_decode_str(segment)
        .decode_utf8_lossy()
        .into_owned()
}

/// POST /_nnmatrix/forget {user_id, device_id}: drop a device's sessions
/// and delete its store, once it is logged out (or to be given up).
async fn forget(state: &AppState, body: &serde_json::Value) -> Result<Response, ProxyError> {
    let (Some(user_id), Some(device_id)) = (body["user_id"].as_str(), body["device_id"].as_str())
    else {
        return Ok(json_error(
            StatusCode::BAD_REQUEST,
            "missing user_id or device_id",
        ));
    };
    let Ok(user_id) = ruma::OwnedUserId::try_from(user_id) else {
        return Ok(json_error(StatusCode::BAD_REQUEST, "invalid user_id"));
    };
    let device_id = ruma::OwnedDeviceId::from(device_id);
    for ctx in state.sessions.list().await {
        if ctx.user_id == user_id && ctx.device_id == device_id {
            state.sessions.remove(&ctx).await;
        }
    }
    crate::proxy::forget_store(&crate::crypto::machine::account_store_dir(
        &state.config,
        &user_id,
        &device_id,
    ));
    Ok(Json(serde_json::json!({})).into_response())
}

/// The /_nnmatrix/debug/* routes behind `ctl debug`.
async fn debug(
    state: &AppState,
    method: &str,
    path: &[&str],
    query: &std::collections::HashMap<String, String>,
    body: &serde_json::Value,
) -> Result<Response, ProxyError> {
    let user_id = query.get("user_id").cloned();
    let session = || resolve_session(state, user_id.as_deref());
    let answer = |result: anyhow::Result<serde_json::Value>| match result {
        Ok(value) => Json(value).into_response(),
        Err(e) => json_error(StatusCode::CONFLICT, format!("{e:#}")),
    };
    let bad_request = |message: String| Ok(json_error(StatusCode::BAD_REQUEST, message));

    match (method, path) {
        ("GET", ["check"]) => Ok(Json(diagnose::check(state).await).into_response()),
        ("GET", ["report"]) => Ok(Json(diagnose::report(state).await).into_response()),
        ("GET", ["session"]) => match session().await {
            Ok(ctx) => Ok(Json(diagnose::session(state, &ctx).await).into_response()),
            Err(response) => Ok(*response),
        },
        ("GET", ["devices"]) => {
            let ctx = match session().await {
                Ok(ctx) => ctx,
                Err(response) => return Ok(*response),
            };
            let user = match query.get("user") {
                Some(user) => match diagnose::parse_user(user) {
                    Ok(user) => user,
                    Err(e) => return bad_request(e.to_string()),
                },
                None => ctx.user_id.clone(),
            };
            Ok(answer(diagnose::devices(&ctx, &user).await))
        }
        ("GET", ["room", room_id]) => {
            let Ok(room_id) = room_id.parse() else {
                return bad_request(format!("{room_id:?} is not a room ID"));
            };
            match session().await {
                Ok(ctx) => Ok(answer(diagnose::room(&ctx, &room_id).await)),
                Err(response) => Ok(*response),
            }
        }
        ("GET", ["event", room_id, event_id]) => {
            let Ok(room_id) = room_id.parse() else {
                return bad_request(format!("{room_id:?} is not a room ID"));
            };
            match session().await {
                Ok(ctx) => Ok(answer(diagnose::event(&ctx, &room_id, event_id).await)),
                Err(response) => Ok(*response),
            }
        }
        ("GET", ["logs"]) => {
            let level = query.get("level").map_or("info", String::as_str);
            let Ok(level) = level.parse::<tracing::Level>() else {
                return bad_request(format!("{level:?} is not a log level (error, warn, info)"));
            };
            let limit = query
                .get("limit")
                .and_then(|limit| limit.parse().ok())
                .unwrap_or(50);
            Ok(Json(diagnose::logs(state, level, limit)).into_response())
        }
        ("POST", ["log-level"]) => {
            let Some(filter) = body.get("filter").and_then(|v| v.as_str()) else {
                return bad_request("missing filter".to_owned());
            };
            let Some(control) = &state.log_control else {
                return Ok(json_error(
                    StatusCode::CONFLICT,
                    "this proxy does not control its own logging",
                ));
            };
            match control(filter) {
                Ok(()) => {
                    tracing::info!(filter, "log filter changed");
                    Ok(Json(serde_json::json!({ "filter": filter })).into_response())
                }
                Err(e) => bad_request(format!("{e:#}")),
            }
        }
        _ => Ok(json_error(
            StatusCode::NOT_FOUND,
            format!("unknown debug route: {method} {}", path.join("/")),
        )),
    }
}

/// The query's parameters, percent-decoded (as clients encode them: a
/// user ID's '@' and ':' among others). '+' stays '+': Matrix IDs may hold
/// it, and no client here encodes spaces so.
fn parse_query(query: Option<&str>) -> std::collections::HashMap<String, String> {
    query
        .unwrap_or_default()
        .split('&')
        .filter_map(|kv| {
            let (k, v) = kv.split_once('=')?;
            Some((decode(k), decode(v)))
        })
        .collect()
}

fn json_params(body: &serde_json::Value) -> std::collections::HashMap<String, String> {
    body.as_object()
        .map(|o| {
            o.iter()
                .filter_map(|(k, v)| Some((k.clone(), v.as_str()?.to_owned())))
                .collect()
        })
        .unwrap_or_default()
}

/// Resolve the session and the "other user" of a verification from request
/// parameters (`user_id` selects the session, `with_user` the counterpart;
/// both default sensibly for the single-account own-device case).
async fn verify_target(
    state: &AppState,
    params: &std::collections::HashMap<String, String>,
) -> Result<(Arc<AccountContext>, ruma::OwnedUserId), Box<Response>> {
    let ctx = resolve_session(state, params.get("user_id").map(String::as_str)).await?;
    let with_user = match params.get("with_user") {
        Some(user) => user.parse().map_err(|_| {
            Box::new(json_error(
                StatusCode::BAD_REQUEST,
                format!("invalid with_user: {user}"),
            ))
        })?,
        None => ctx.user_id.clone(),
    };
    Ok((ctx, with_user))
}

fn verify_result(result: anyhow::Result<serde_json::Value>) -> Result<Response, ProxyError> {
    match result {
        Ok(value) => Ok(Json(value).into_response()),
        Err(e) => Ok(json_error(StatusCode::CONFLICT, format!("{e:#}"))),
    }
}

async fn read_json_body(req: Request) -> Result<serde_json::Value, ProxyError> {
    let bytes = axum::body::to_bytes(req.into_body(), 1024 * 1024)
        .await
        .map_err(|e| ProxyError::BadRequest(format!("failed to read body: {e}")))?;
    if bytes.is_empty() {
        return Ok(serde_json::Value::Null);
    }
    serde_json::from_slice(&bytes)
        .map_err(|e| ProxyError::BadRequest(format!("body is not JSON: {e}")))
}

/// Pick the session an admin command applies to: an explicit user_id, or the
/// only active session.
pub async fn resolve_session(
    state: &AppState,
    user_id: Option<&str>,
) -> Result<Arc<AccountContext>, Box<Response>> {
    let sessions = state.sessions.list().await;
    match user_id {
        Some(user_id) => sessions
            .into_iter()
            .find(|ctx| ctx.user_id.as_str() == user_id)
            .ok_or_else(|| {
                Box::new(json_error(
                    StatusCode::NOT_FOUND,
                    format!("no active session for {user_id}"),
                ))
            }),
        None => match sessions.len() {
            0 => Err(Box::new(json_error(
                StatusCode::CONFLICT,
                match state.sessions.refused().first() {
                    // nnmatrix did connect; say why that was not enough.
                    Some(conflict) => format!("no active sessions: {conflict}"),
                    None => {
                        "no active sessions — connect nnmatrix through the proxy first".to_owned()
                    }
                },
            ))),
            1 => Ok(sessions.into_iter().next().unwrap()),
            _ => Err(Box::new(json_error(
                StatusCode::CONFLICT,
                format!(
                    "multiple sessions active, pass user_id: {}",
                    sessions
                        .iter()
                        .map(|c| c.user_id.as_str())
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            ))),
        },
    }
}

async fn status(state: &AppState) -> Result<Response, ProxyError> {
    let mut sessions = Vec::new();
    for ctx in state.sessions.list().await {
        let cross_signing = ctx.olm.cross_signing_status().await;
        let backup_machine = ctx.olm.backup_machine();
        let backup_keys = backup_machine.get_backup_keys().await.ok();
        // Base64, as other clients display them (Element's "Session key" is
        // the ed25519 one); the derived Serialize emits raw byte arrays.
        let identity_keys = ctx.olm.identity_keys();
        sessions.push(serde_json::json!({
            "user_id": ctx.user_id.as_str(),
            "device_id": ctx.device_id.as_str(),
            "identity_keys": {
                "ed25519": identity_keys.ed25519.to_base64(),
                "curve25519": identity_keys.curve25519.to_base64(),
            },
            "cross_signing": {
                "has_master": cross_signing.has_master,
                "has_self_signing": cross_signing.has_self_signing,
                "has_user_signing": cross_signing.has_user_signing,
            },
            "backup": {
                "enabled": backup_machine.enabled().await,
                "version": backup_keys.and_then(|k| k.backup_version),
            },
        }));
    }
    let refused: Vec<_> = state
        .sessions
        .refused()
        .iter()
        .map(|conflict| {
            serde_json::json!({
                "user_id": conflict.user_id.as_str(),
                "device_id": conflict.device_id.as_str(),
                "detail": conflict.detail(),
            })
        })
        .collect();
    let body = serde_json::json!({
        "version": env!("CARGO_PKG_VERSION"),
        "homeservers": state.homeservers.list(),
        "sessions": sessions,
        "refused": refused,
        "uptime_secs": state.started.elapsed().map(|d| d.as_secs()).unwrap_or_default(),
    });
    Ok(Json(body).into_response())
}

/// Export all room keys as a passphrase-protected blob (spec key-export
/// format, importable by Element too).
async fn keys_export(state: &AppState, body: serde_json::Value) -> Result<Response, ProxyError> {
    let Some(passphrase) = body.get("passphrase").and_then(|v| v.as_str()) else {
        return Ok(json_error(StatusCode::BAD_REQUEST, "missing passphrase"));
    };
    let ctx = match resolve_session(state, body.get("user_id").and_then(|v| v.as_str())).await {
        Ok(ctx) => ctx,
        Err(response) => return Ok(*response),
    };
    let keys = ctx
        .olm
        .store()
        .export_room_keys(|_| true)
        .await
        .map_err(|e| ProxyError::Internal(e.into()))?;
    let count = keys.len();
    let passphrase = passphrase.to_owned();
    let export = tokio::task::spawn_blocking(move || {
        matrix_sdk_crypto::encrypt_room_key_export(&keys, &passphrase, 100_000)
    })
    .await
    .map_err(|e| ProxyError::Internal(e.into()))?
    .map_err(|e| ProxyError::Internal(e.into()))?;
    Ok(Json(serde_json::json!({ "count": count, "export": export })).into_response())
}

/// The most PBKDF2 rounds a key export may ask for. The import derives
/// its key with as many as the file says, up to 2^32: hours of CPU, for a
/// file someone sent.
pub(crate) const MAX_KEY_EXPORT_ROUNDS: u32 = crate::crypto::MAX_PBKDF2_ROUNDS;

/// The PBKDF2 round count in a key export's header, read the way
/// matrix-sdk-crypto reads it: the lines between the armor, base64, then
/// version (1 byte), salt (16), IV (16) and rounds (4, big-endian). None
/// for input it fails on before deriving a key.
fn key_export_rounds(data: &str) -> Option<u32> {
    const HEADER: &str = "-----BEGIN MEGOLM SESSION DATA-----";
    const FOOTER: &str = "-----END MEGOLM SESSION DATA-----";
    let payload: String = data
        .lines()
        .filter(|line| !(line.starts_with(HEADER) || line.starts_with(FOOTER)))
        .collect();
    let decoded = matrix_sdk_crypto::vodozemac::base64_decode(payload).ok()?;
    let rounds = decoded.get(33..37)?;
    Some(u32::from_be_bytes(rounds.try_into().ok()?))
}

/// Import room keys from a passphrase-protected export blob.
async fn keys_import(state: &AppState, body: serde_json::Value) -> Result<Response, ProxyError> {
    let (Some(passphrase), Some(data)) = (
        body.get("passphrase").and_then(|v| v.as_str()),
        body.get("data").and_then(|v| v.as_str()),
    ) else {
        return Ok(json_error(
            StatusCode::BAD_REQUEST,
            "missing passphrase or data",
        ));
    };
    let ctx = match resolve_session(state, body.get("user_id").and_then(|v| v.as_str())).await {
        Ok(ctx) => ctx,
        Err(response) => return Ok(*response),
    };
    if let Some(rounds) = key_export_rounds(data)
        && rounds > MAX_KEY_EXPORT_ROUNDS
    {
        return Ok(json_error(
            StatusCode::BAD_REQUEST,
            format!(
                "the export asks for {rounds} key derivation rounds, more than the \
                 {MAX_KEY_EXPORT_ROUNDS} nnmatrix-e2ee computes; export the keys again"
            ),
        ));
    }
    // Seconds of PBKDF2 at worst: not on the threads that serve the client.
    let (data, passphrase) = (data.to_owned(), passphrase.to_owned());
    let decrypted = tokio::task::spawn_blocking(move || {
        matrix_sdk_crypto::decrypt_room_key_export(data.as_bytes(), &passphrase)
    })
    .await
    .map_err(|e| ProxyError::Internal(e.into()))?;
    let keys = match decrypted {
        Ok(keys) => keys,
        Err(e) => {
            return Ok(json_error(
                StatusCode::BAD_REQUEST,
                format!("could not decrypt export: {e}"),
            ));
        }
    };
    let result = ctx
        .olm
        .store()
        .import_room_keys(keys, None, |_, _| {})
        .await
        .map_err(|e| ProxyError::Internal(e.into()))?;
    // Placeholders the client is showing may be decryptable now.
    ctx.repairs.note_bulk_import();
    Ok(Json(serde_json::json!({
        "imported": result.imported_count,
        "total": result.total_count,
    }))
    .into_response())
}

async fn bootstrap(state: &AppState, body: serde_json::Value) -> Result<Response, ProxyError> {
    let recovery_key = body
        .get("recovery_key")
        .and_then(|v| v.as_str())
        .ok_or_else(|| ProxyError::BadRequest("missing recovery_key".into()))?;
    let user_id = body.get("user_id").and_then(|v| v.as_str());

    let ctx = match resolve_session(state, user_id).await {
        Ok(ctx) => ctx,
        Err(response) => return Ok(*response),
    };

    match crate::crypto::ssss::bootstrap(&ctx, recovery_key).await {
        Ok(report) => {
            // The backup restore may have brought keys for placeholders the
            // client is showing.
            ctx.repairs.note_bulk_import();
            Ok(Json(serde_json::to_value(report).unwrap()).into_response())
        }
        Err(e) => {
            tracing::error!(error = ?e, "bootstrap failed");
            Ok(json_error(
                StatusCode::INTERNAL_SERVER_ERROR,
                format!("{e:#}"),
            ))
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn key_export_rounds_are_read_from_the_header() {
        let export = |rounds: u32| {
            let mut bytes = vec![1u8];
            bytes.extend([0u8; 32]);
            bytes.extend(rounds.to_be_bytes());
            bytes.extend([0u8; 48]);
            let payload = matrix_sdk_crypto::vodozemac::base64_encode(bytes);
            let (first, rest) = payload.split_at(40);
            format!(
                "-----BEGIN MEGOLM SESSION DATA-----\r\n{first}\n{rest}\n\
                 -----END MEGOLM SESSION DATA-----\n"
            )
        };
        for rounds in [0, 1, 500_000, u32::MAX] {
            assert_eq!(key_export_rounds(&export(rounds)), Some(rounds));
        }
        // What matrix-sdk-crypto writes.
        let written = matrix_sdk_crypto::encrypt_room_key_export(&[], "passphrase", 1234).unwrap();
        assert_eq!(key_export_rounds(&written), Some(1234));
        // Too short or not base64: it fails before deriving anything.
        for data in [
            "",
            "-----BEGIN MEGOLM SESSION DATA-----\nAQID\n",
            "not base64!",
        ] {
            assert_eq!(key_export_rounds(data), None, "{data:?}");
        }
    }

    #[test]
    fn only_the_version_route_is_public() {
        use axum::http::Method;
        assert!(is_public(&Method::GET, "version"));
        assert!(is_public(&Method::GET, "version/"));
        for (method, sub) in [
            (Method::POST, "version"),
            (Method::GET, "status"),
            (Method::GET, "versions"),
            (Method::GET, "version/x"),
            (Method::GET, "debug/version"),
            (Method::GET, ""),
        ] {
            assert!(!is_public(&method, sub), "{method} {sub}");
        }
    }

    #[test]
    fn parse_query_takes_values_verbatim() {
        let query = parse_query(Some("user_id=@a=b:example.org&with_user=@c:example.org"));
        // Matrix IDs may contain '='; only the first one separates the key.
        assert_eq!(query["user_id"], "@a=b:example.org");
        assert_eq!(query["with_user"], "@c:example.org");
        assert_eq!(query.len(), 2);
    }

    #[test]
    fn parse_query_decodes_values() {
        let query = parse_query(Some(
            "user_id=%40a%3Aexample.org&with_user=@b+c:example.org",
        ));
        assert_eq!(query["user_id"], "@a:example.org");
        assert_eq!(query["with_user"], "@b+c:example.org");
    }

    #[test]
    fn parse_query_ignores_junk() {
        assert!(parse_query(None).is_empty());
        assert!(parse_query(Some("")).is_empty());
        let query = parse_query(Some("flag&user_id=@a:b&&"));
        assert_eq!(query.len(), 1);
        assert_eq!(query["user_id"], "@a:b");
    }

    #[test]
    fn json_params_keeps_only_strings() {
        let params = json_params(&serde_json::json!({
            "device_id": "ABCDEF",
            "count": 3,
            "nested": { "a": "b" },
            "nothing": null,
        }));
        assert_eq!(params.len(), 1);
        assert_eq!(params["device_id"], "ABCDEF");
        // A missing or non-object body means no parameters, not an error.
        assert!(json_params(&serde_json::Value::Null).is_empty());
        assert!(json_params(&serde_json::json!(["device_id"])).is_empty());
    }
}
