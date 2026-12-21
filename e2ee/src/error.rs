use axum::Json;
use axum::http::StatusCode;
use axum::response::{IntoResponse, Response};

use crate::crypto::device::{DeviceConflict, DeviceUnchecked};
use crate::session::TokenRejected;

/// Errors surfaced to the client as Matrix-style JSON errors.
#[derive(Debug, thiserror::Error)]
pub enum ProxyError {
    #[error("upstream request failed: {0}")]
    Upstream(reqwest::Error),
    #[error("{0}")]
    Internal(#[from] anyhow::Error),
    #[error("{0}")]
    BadRequest(String),
    /// A request the proxy will not serve (e.g. for a homeserver it does
    /// not serve).
    #[error("{0}")]
    Forbidden(String),
    /// An endpoint the proxy does not support (yet), which it must not pass
    /// through either: the client is to fall back to another.
    #[error("{0}")]
    Unrecognized(String),
    #[error("{0}")]
    DeviceConflict(#[from] DeviceConflict),
    #[error("{0}")]
    DeviceUnchecked(#[from] DeviceUnchecked),
    /// A request that only the session may handle, without a token.
    #[error("the request needs an access token")]
    MissingToken,
    /// The homeserver rejected the token: its answer goes to the client.
    #[error("{0}")]
    TokenRejected(#[from] TokenRejected),
    /// A request that only the session may handle, whose session could
    /// not be set up (the homeserver did not answer, the store would not
    /// open). Passed through it would leak plaintext or lose room keys.
    #[error("could not set up the session, so the request was not sent: {0:#}")]
    SessionUnavailable(anyhow::Error),
}

impl From<reqwest::Error> for ProxyError {
    /// The error names the URL, which may carry the client's query string,
    /// a legacy `access_token=` included; it goes into the log and back to
    /// the client. Keep the path only.
    fn from(mut error: reqwest::Error) -> Self {
        if let Some(url) = error.url_mut() {
            url.set_query(None);
        }
        ProxyError::Upstream(error)
    }
}

impl IntoResponse for ProxyError {
    fn into_response(self) -> Response {
        let status = match &self {
            // The homeserver's own answer (M_UNKNOWN_TOKEN, soft_logout),
            // which the client acts on.
            ProxyError::TokenRejected(rejected) => {
                tracing::info!(status = %rejected.status, "the homeserver rejected an access token");
                let status = StatusCode::from_u16(rejected.status.as_u16())
                    .unwrap_or(StatusCode::UNAUTHORIZED);
                return (status, Json(rejected.body.clone())).into_response();
            }
            ProxyError::MissingToken => {
                let body = serde_json::json!({
                    "errcode": "M_MISSING_TOKEN",
                    "error": "nnmatrix-e2ee: missing access token",
                });
                return (StatusCode::UNAUTHORIZED, Json(body)).into_response();
            }
            ProxyError::Forbidden(message) | ProxyError::Unrecognized(message) => {
                let (status, errcode) = match &self {
                    ProxyError::Forbidden(_) => (StatusCode::FORBIDDEN, "M_FORBIDDEN"),
                    _ => (StatusCode::NOT_FOUND, "M_UNRECOGNIZED"),
                };
                tracing::warn!(%message, "request refused");
                let body = serde_json::json!({"errcode": errcode, "error": message});
                return (status, Json(body)).into_response();
            }
            ProxyError::Upstream(_) => StatusCode::BAD_GATEWAY,
            ProxyError::Internal(_) => StatusCode::INTERNAL_SERVER_ERROR,
            ProxyError::BadRequest(_) => StatusCode::BAD_REQUEST,
            ProxyError::DeviceConflict(_) => StatusCode::CONFLICT,
            // The homeserver's failure, and nnmatrix syncs again after a 502.
            ProxyError::DeviceUnchecked(_) | ProxyError::SessionUnavailable(_) => {
                StatusCode::BAD_GATEWAY
            }
        };
        tracing::error!(error = ?self, "request failed");
        let body = serde_json::json!({
            "errcode": "M_UNKNOWN",
            "error": format!("nnmatrix-e2ee: {self}"),
        });
        (status, Json(body)).into_response()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[tokio::test]
    async fn upstream_errors_do_not_repeat_the_query() {
        // Nothing listens on port 1 (where WSL2 may leave the connection
        // hanging rather than refuse it: either way, an error).
        let error = reqwest::Client::builder()
            .connect_timeout(std::time::Duration::from_millis(500))
            .build()
            .unwrap()
            .get("http://127.0.0.1:1/_matrix/client/v3/sync?access_token=syt_secret&since=s1")
            .send()
            .await
            .unwrap_err();
        let error = ProxyError::from(error);
        let text = format!("{error} {error:?}");
        assert!(!text.contains("syt_secret"), "{text}");
        assert!(text.contains("/_matrix/client/v3/sync"), "{text}");
    }
}
