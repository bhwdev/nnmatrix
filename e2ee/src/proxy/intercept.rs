use std::sync::Arc;

use anyhow::Context as _;
use axum::body::Body;
use axum::extract::Request;
use axum::http::header;
use axum::response::Response;
use ruma::OwnedRoomId;

use crate::crypto::decrypt;
use crate::error::ProxyError;
use crate::proxy::AppState;
use crate::proxy::routes::Route;
use crate::session::AccountContext;

/// Build a response from raw bytes, preserving the upstream content type.
pub fn raw_response(
    status: u16,
    content_type: Option<header::HeaderValue>,
    bytes: Vec<u8>,
) -> Result<Response, ProxyError> {
    let mut builder = Response::builder().status(status);
    if let Some(ct) = content_type {
        builder = builder.header(header::CONTENT_TYPE, ct);
    }
    builder
        .body(Body::from(bytes))
        .map_err(|e| ProxyError::Internal(e.into()))
}

/// A PUT whose body names media in FIELD that must be readable by anyone
/// (see `Route::PlaintextMedia`): re-upload it in the clear if the proxy
/// encrypted it, then forward the PUT.
pub async fn handle_plaintext_media_put(
    state: &AppState,
    ctx: Arc<AccountContext>,
    req: Request,
    field: &str,
) -> Result<Response, ProxyError> {
    let path_and_query = req
        .uri()
        .path_and_query()
        .map(|pq| pq.as_str().to_owned())
        .unwrap_or_else(|| "/".to_owned());
    let bytes = axum::body::to_bytes(req.into_body(), 1024 * 1024)
        .await
        .map_err(|e| ProxyError::BadRequest(format!("nnmatrix-e2ee: unreadable body: {e}")))?;
    let mut body: serde_json::Value = serde_json::from_slice(&bytes)
        .map_err(|e| ProxyError::BadRequest(format!("nnmatrix-e2ee: body is not JSON: {e}")))?;
    crate::crypto::media::reupload_field_plaintext(state, &ctx, &mut body, field).await?;
    let upstream_resp = state
        .upstream()
        .http
        .put(state.upstream().url(&path_and_query))
        .bearer_auth(&ctx.token)
        .json(&body)
        .send()
        .await?;
    let status = upstream_resp.status();
    let content_type = upstream_resp.headers().get(header::CONTENT_TYPE).cloned();
    let bytes = upstream_resp.bytes().await?;
    raw_response(status.as_u16(), content_type, bytes.to_vec())
}

/// GET /versions: the homeserver's answer, with the flag that says the proxy
/// handles sliding sync (which a client should use only if the homeserver
/// supports it too).
pub async fn handle_versions(state: &AppState, req: Request) -> Result<Response, ProxyError> {
    let path_and_query = req
        .uri()
        .path_and_query()
        .map(|pq| pq.as_str().to_owned())
        .unwrap_or_else(|| "/".to_owned());
    let upstream_resp = state
        .upstream()
        .http
        .get(state.upstream().url(&path_and_query))
        .send()
        .await?;
    let status = upstream_resp.status();
    let content_type = upstream_resp.headers().get(header::CONTENT_TYPE).cloned();
    let bytes = upstream_resp.bytes().await?;
    if !status.is_success() {
        return raw_response(status.as_u16(), content_type, bytes.to_vec());
    }
    let mut body: serde_json::Value =
        serde_json::from_slice(&bytes).context("/versions response is not valid JSON")?;
    if let Some(body) = body.as_object_mut() {
        let features = body
            .entry("unstable_features")
            .or_insert_with(|| serde_json::json!({}));
        if let Some(features) = features.as_object_mut() {
            features.insert(crate::crypto::sss::CAPABILITY.to_owned(), true.into());
        }
    }
    let bytes = serde_json::to_vec(&body).context("failed to serialize /versions")?;
    raw_response(200, content_type, bytes)
}

/// Forward a GET request upstream with the session's token and parse the JSON
/// response. Returns Err(raw response) for non-success statuses so callers can
/// relay upstream errors verbatim.
pub async fn forward_get_json(
    state: &AppState,
    ctx: &AccountContext,
    path_and_query: &str,
) -> Result<Result<(Option<header::HeaderValue>, serde_json::Value), Response>, ProxyError> {
    let upstream_resp = state
        .upstream()
        .http
        .get(state.upstream().url(path_and_query))
        .bearer_auth(&ctx.token)
        .send()
        .await?;

    let status = upstream_resp.status();
    let content_type = upstream_resp.headers().get(header::CONTENT_TYPE).cloned();
    let bytes = upstream_resp.bytes().await?;

    if !status.is_success() {
        return Ok(Err(raw_response(
            status.as_u16(),
            content_type,
            bytes.to_vec(),
        )?));
    }
    let body: serde_json::Value =
        serde_json::from_slice(&bytes).context("upstream response is not valid JSON")?;
    Ok(Ok((content_type, body)))
}

/// Intercept event-returning GETs (/messages, /context/{e}, /event/{e},
/// /notifications) and decrypt any m.room.encrypted events in the response.
pub async fn handle_history_get(
    state: &AppState,
    ctx: Arc<AccountContext>,
    req: Request,
    route: Route,
) -> Result<Response, ProxyError> {
    // Extract what we need and drop the request: holding &Request across an
    // await would make this future non-Send.
    let path_and_query = req
        .uri()
        .path_and_query()
        .map(|pq| pq.as_str().to_owned())
        .unwrap_or_else(|| "/".to_owned());
    drop(req);

    let (content_type, mut body) = match forward_get_json(state, &ctx, &path_and_query).await? {
        Ok(ok) => ok,
        Err(error_response) => return Ok(error_response),
    };

    let room_id: Option<OwnedRoomId> = match &route {
        Route::Messages { room_id }
        | Route::Context { room_id }
        | Route::RoomEvent { room_id }
        | Route::Relations { room_id } => room_id.parse().ok(),
        _ => None,
    };

    if route == Route::Notifications {
        decrypt::process_notifications_body(&ctx, &mut body).await;
    } else if let Some(room_id) = room_id {
        match route {
            // Relations and threads come in chunks, like messages.
            Route::Messages { .. } | Route::Relations { .. } => {
                decrypt::process_messages_body(&ctx, &room_id, &mut body).await
            }
            Route::Context { .. } => decrypt::process_context_body(&ctx, &room_id, &mut body).await,
            Route::RoomEvent { .. } => decrypt::process_event_body(&ctx, &room_id, &mut body).await,
            _ => {}
        }
    }

    let bytes =
        serde_json::to_vec(&body).map_err(|e| ProxyError::Internal(anyhow::Error::from(e)))?;
    raw_response(200, content_type, bytes)
}
