pub mod intercept;
pub mod login;
pub mod passthrough;
pub mod routes;

use std::net::{IpAddr, SocketAddr};
use std::sync::Arc;

use axum::Router;
use axum::extract::{Request, State};
use axum::http::{HeaderValue, StatusCode, header};
use axum::response::{IntoResponse as _, Response};
use percent_encoding::percent_decode_str;

use crate::config::Config;
use crate::crypto::device::{DeviceConflict, DeviceUnchecked};
use crate::error::ProxyError;
use crate::homeservers::{Homeservers, Named};
use crate::logbuf::LogBuffer;
use crate::session::{AccountContext, SessionManager, TokenRejected};
use crate::upstream::Upstream;

use self::passthrough::passthrough;
use self::routes::{Route, classify};

/// Replaces the log filter of the running process (e.g. "debug",
/// "nnmatrix_e2ee=trace").
pub type LogControl = Arc<dyn Fn(&str) -> anyhow::Result<()> + Send + Sync>;

#[derive(Clone)]
pub struct AppState {
    pub config: Arc<Config>,
    /// The homeserver of the request at hand (see `crate::homeservers`):
    /// None outside requests, and for requests that name none where the
    /// config names no default either (admin requests).
    pub upstream: Option<Upstream>,
    /// The homeservers served.
    pub homeservers: Arc<Homeservers>,
    pub sessions: SessionManager,
    pub started: std::time::SystemTime,
    /// Recent log lines, for `ctl debug logs`.
    pub logs: Arc<LogBuffer>,
    /// None where this process does not own the logging setup.
    pub log_control: Option<LogControl>,
    /// What the admin API requires: the configured token, or one drawn for
    /// this run.
    pub admin_token: Arc<str>,
    /// Where clients reach the proxy (wildcard binds through loopback):
    /// what the version route's proof is about. Set to the bound address
    /// once the listener is bound.
    pub reached_at: SocketAddr,
}

impl AppState {
    pub async fn new(config: Arc<Config>) -> anyhow::Result<Self> {
        let homeservers = Arc::new(Homeservers::load(&config)?);
        let upstream = homeservers.default();
        let admin_token = match &config.admin_token {
            Some(token) => token.as_str().into(),
            None => crate::secret::generate_token()?.into(),
        };
        Ok(Self {
            reached_at: crate::config::connect_addr(config.listen),
            config,
            upstream,
            homeservers,
            sessions: SessionManager::default(),
            started: std::time::SystemTime::now(),
            logs: Arc::default(),
            log_control: None,
            admin_token,
        })
    }
}

impl AppState {
    /// The homeserver of the request at hand. Only for handlers of
    /// requests to a homeserver, which `handle` routes there only with one.
    pub fn upstream(&self) -> &Upstream {
        self.upstream
            .as_ref()
            .expect("a request to a homeserver has a homeserver")
    }
}

pub fn router(state: AppState) -> Router {
    Router::new()
        .fallback(handle)
        .with_state(state)
        .layer(axum::middleware::map_response(harden_response))
}

/// What a browser may do with anything the proxy serves: nothing much. A
/// decrypted attachment is whatever its sender made it, HTML and scripts
/// included, and the proxy's origin is one whose admin API and media
/// downloads (with a borrowed session token) answer without credentials of
/// the caller's own. So no scripts, no plugins, a sandboxed origin of its
/// own, no content sniffing and no embedding by other sites.
const CONTENT_SECURITY_POLICY: &str = "sandbox; default-src 'none'; script-src 'none'; \
     style-src 'unsafe-inline'; media-src 'self'; object-src 'self'; frame-ancestors 'none'";

async fn harden_response(mut response: Response) -> Response {
    let headers = response.headers_mut();
    headers.insert(
        header::CONTENT_SECURITY_POLICY,
        HeaderValue::from_static(CONTENT_SECURITY_POLICY),
    );
    headers.insert(
        header::X_CONTENT_TYPE_OPTIONS,
        HeaderValue::from_static("nosniff"),
    );
    headers.insert(
        "cross-origin-resource-policy",
        HeaderValue::from_static("same-origin"),
    );
    response
}

/// The host a request addresses, if it is a name other than localhost's.
/// A browser sends the name of the site it thinks it talks to: a web page
/// whose name an attacker's DNS points at 127.0.0.1 (DNS rebinding) would
/// otherwise be same-origin with the proxy, and read what it answers.
/// Addresses (any) and localhost names cannot be rebound.
fn foreign_host(req: &Request) -> Option<String> {
    let host = match req.headers().get(header::HOST) {
        Some(value) => match value.to_str() {
            Ok(host) => host.to_owned(),
            Err(_) => return Some(String::from_utf8_lossy(value.as_bytes()).into_owned()),
        },
        // HTTP/2 names it in the URI; HTTP/1.0 maybe nowhere.
        None => req.uri().authority()?.as_str().to_owned(),
    };
    let name = host_name(&host);
    let ours = name.parse::<IpAddr>().is_ok() || crate::config::is_loopback_name(name);
    (!ours).then_some(host)
}

/// The name in a Host header, without its port.
fn host_name(host: &str) -> &str {
    if let Some(bracketed) = host.strip_prefix('[') {
        return bracketed.split(']').next().unwrap_or(bracketed);
    }
    match host.rsplit_once(':') {
        Some((name, port)) if port.bytes().all(|byte| byte.is_ascii_digit()) => name,
        _ => host,
    }
}

/// Extract the client's access token (Authorization header or, legacy,
/// ?access_token= query parameter).
fn bearer_token(req: &Request) -> Option<String> {
    if let Some(token) = req
        .headers()
        .get(header::AUTHORIZATION)
        .and_then(|v| v.to_str().ok())
        .and_then(|v| v.strip_prefix("Bearer "))
    {
        return Some(token.to_owned());
    }
    req.uri().query().and_then(|q| {
        q.split('&')
            .find_map(|kv| kv.strip_prefix("access_token=").map(ToOwned::to_owned))
    })
}

/// The account context for a token, set up if need be.
async fn session(state: &AppState, token: &str) -> Result<Arc<AccountContext>, ProxyError> {
    let error = match state
        .sessions
        .get_or_init(&state.config, state.upstream(), token)
        .await
    {
        Ok(ctx) => return Ok(ctx),
        Err(e) => e,
    };
    let error = match error.downcast::<DeviceConflict>() {
        Ok(conflict) => return Err(conflict.into()),
        Err(other) => other,
    };
    let error = match error.downcast::<DeviceUnchecked>() {
        Ok(unchecked) => return Err(unchecked.into()),
        Err(other) => other,
    };
    match error.downcast::<TokenRejected>() {
        Ok(rejected) => Err(rejected.into()),
        Err(error) => Err(ProxyError::SessionUnavailable(error)),
    }
}

/// The session of a request that may pass through without one (None):
/// fetched events stay ciphertext, downloads stay encrypted, and for a
/// token it rejects, the homeserver's answer is the authoritative one. A
/// session held back over its device's keys is an error all the same: its
/// token is good, and the client is to learn why it gets ciphertext.
async fn optional_session(
    state: &AppState,
    token: Option<String>,
) -> Result<Option<Arc<AccountContext>>, ProxyError> {
    let Some(token) = token else {
        return Ok(None);
    };
    match session(state, &token).await {
        Ok(ctx) => Ok(Some(ctx)),
        Err(error @ (ProxyError::DeviceConflict(_) | ProxyError::DeviceUnchecked(_))) => Err(error),
        Err(error) => {
            tracing::warn!(?error, "could not initialize session; passing through");
            Ok(None)
        }
    }
}

/// The session of a request that must not pass through without one: a
/// send or an upload would reach the homeserver in the clear, and a sync's
/// to-device events, room keys among them, would go to the client and be
/// lost to the session for good.
async fn required_session(
    state: &AppState,
    token: Option<String>,
) -> Result<Arc<AccountContext>, ProxyError> {
    session(state, &token.ok_or(ProxyError::MissingToken)?).await
}

/// Does the homeserver get the path the request was routed by? The
/// upstream URL is a WHATWG URL, whose parser resolves dot segments (also
/// percent-encoded ones, `%2e%2e`) and reads a backslash as a slash: routed
/// as something else, `/rooms/R/send/T/x/../TXN` would pass through and
/// arrive as a send, in the clear.
fn path_reaches_upstream(path: &str) -> bool {
    let segments = |path: &str| -> Vec<Vec<u8>> {
        path.split('/')
            .map(|segment| percent_decode_str(segment).collect())
            .collect()
    };
    let mut url: reqwest::Url = "https://homeserver.invalid/".parse().expect("a valid URL");
    url.set_path(path);
    segments(path) == segments(url.path())
}

/// Take the homeserver a request names off its path (see
/// `crate::homeservers`), and make it the state's upstream.
fn select_homeserver(state: &mut AppState, req: &mut Request) -> Result<(), ProxyError> {
    let (url, rest) = match crate::homeservers::named(req.uri().path()) {
        Named::None => return Ok(()),
        Named::Invalid(why) => {
            return Err(ProxyError::BadRequest(format!(
                "nnmatrix-e2ee: the path names no valid homeserver: {why}"
            )));
        }
        Named::Homeserver(url, rest) => (url, rest.to_owned()),
    };
    let Some(upstream) = state.homeservers.get(&url) else {
        return Err(ProxyError::Forbidden(format!(
            "nnmatrix-e2ee: {url} is not a homeserver this proxy serves (add it with POST \
             /_nnmatrix/homeservers)"
        )));
    };
    let path_and_query = match req.uri().query() {
        Some(query) => format!("{rest}?{query}"),
        None => rest,
    };
    *req.uri_mut() = path_and_query
        .parse()
        .map_err(|e| ProxyError::BadRequest(format!("nnmatrix-e2ee: invalid path: {e}")))?;
    state.upstream = Some(upstream);
    Ok(())
}

async fn handle(
    State(mut state): State<AppState>,
    mut req: Request,
) -> Result<Response, ProxyError> {
    if let Some(host) = foreign_host(&req) {
        tracing::warn!(host, path = %req.uri().path(), "refused a request addressed to another host");
        let body = serde_json::json!({
            "errcode": "M_FORBIDDEN",
            "error": format!(
                "nnmatrix-e2ee: address the proxy as localhost or by IP address, not as {host:?}"
            ),
        });
        return Ok((StatusCode::FORBIDDEN, axum::Json(body)).into_response());
    }
    select_homeserver(&mut state, &mut req)?;
    if !path_reaches_upstream(req.uri().path()) {
        tracing::warn!(path = %req.uri().path(), "refused a path the homeserver would read as another");
        return Err(ProxyError::BadRequest(format!(
            "nnmatrix-e2ee: the path {:?} has dot segments or backslashes, which would reach the \
             homeserver as another path",
            req.uri().path()
        )));
    }
    let route = classify(req.method(), req.uri().path());
    tracing::trace!(method = %req.method(), path = %req.uri().path(), ?route, "request");
    // Token must be extracted before any await: holding &Request across an
    // await point would make this future non-Send.
    let token = bearer_token(&req);

    if state.upstream.is_none() && !matches!(route, Route::Admin(_)) {
        return Err(ProxyError::BadRequest(format!(
            "nnmatrix-e2ee: {} names no homeserver, and the config has no default one: \
             prefix it with {}BASE64URL(HOMESERVER-URL)",
            req.uri().path(),
            crate::homeservers::PREFIX
        )));
    }

    match route {
        Route::Admin(sub) => crate::admin::handle(&state, &sub, req).await,
        Route::Refused => Err(ProxyError::BadRequest(format!(
            "nnmatrix-e2ee: {} {} is not a send or an upload the proxy can encrypt; passed \
             through, it might reach the homeserver in the clear",
            req.method(),
            req.uri().path()
        ))),
        Route::Login => login::handle_login(&state, req).await,
        Route::Sync => {
            let ctx = required_session(&state, token).await?;
            crate::crypto::sync::handle_sync(&state, ctx, req).await
        }
        Route::SlidingSync => {
            let ctx = required_session(&state, token).await?;
            crate::crypto::sss::handle_sliding_sync(&state, ctx, req).await
        }
        Route::UnsupportedSlidingSync => Err(ProxyError::Unrecognized(format!(
            "nnmatrix-e2ee does not support this sliding sync endpoint ({} {}): passed through, \
             its to-device events, room keys among them, would be lost to the proxy",
            req.method(),
            req.uri().path()
        ))),
        Route::Versions => intercept::handle_versions(&state, req).await,
        Route::Logout => {
            let ctx = optional_session(&state, token).await?;
            let response = passthrough(&state, req).await?;
            if response.status().is_success()
                && let Some(ctx) = ctx
            {
                tracing::info!(user_id = %ctx.user_id, device_id = %ctx.device_id, "logged out");
                state.sessions.remove(&ctx).await;
                // The device is gone on the homeserver: its keys, media keys
                // and to-device position are of no more use.
                forget_store(&crate::crypto::machine::account_store_dir(
                    &state.config,
                    &ctx.user_id,
                    &ctx.device_id,
                ));
            }
            Ok(response)
        }
        Route::PlaintextMedia { field } => {
            let ctx = required_session(&state, token).await?;
            intercept::handle_plaintext_media_put(&state, ctx, req, field).await
        }
        route @ (Route::Messages { .. }
        | Route::Context { .. }
        | Route::RoomEvent { .. }
        | Route::Relations { .. }
        | Route::Notifications) => match optional_session(&state, token).await? {
            Some(ctx) => intercept::handle_history_get(&state, ctx, req, route).await,
            None => passthrough(&state, req).await,
        },
        Route::Send {
            room_id,
            event_type,
            txn_id,
        } => {
            let ctx = required_session(&state, token).await?;
            crate::crypto::encrypt::handle_send(&state, ctx, req, room_id, event_type, txn_id).await
        }
        Route::MediaUpload => {
            let ctx = required_session(&state, token).await?;
            crate::crypto::media::handle_upload(&state, ctx, req).await
        }
        Route::MediaDownload {
            server,
            media_id,
            authenticated,
        } => {
            // The legacy download path (used by nnmatrix for avatars) carries no
            // Bearer token; borrow any active session's upstream credentials.
            let ctx = if authenticated {
                optional_session(&state, token).await?
            } else {
                // A session on the same homeserver.
                let base = &state.upstream().base;
                state
                    .sessions
                    .list()
                    .await
                    .into_iter()
                    .find(|ctx| &ctx.upstream.base == base)
            };
            match ctx {
                Some(ctx) => {
                    crate::crypto::media::handle_download(&state, ctx, server, media_id).await
                }
                None => passthrough(&state, req).await,
            }
        }
        Route::MediaThumbnail {
            server,
            media_id,
            authenticated,
        } => {
            let ctx = if authenticated {
                optional_session(&state, token).await?
            } else {
                let base = &state.upstream().base;
                state
                    .sessions
                    .list()
                    .await
                    .into_iter()
                    .find(|ctx| &ctx.upstream.base == base)
            };
            let mxc = format!("mxc://{server}/{media_id}");
            let encrypted = match &ctx {
                Some(ctx) => ctx.media.get(&mxc).await.is_some(),
                None => false,
            };
            match ctx {
                // Encrypted media: the original, decrypted, stands in.
                Some(ctx) if encrypted => {
                    crate::crypto::media::handle_download(&state, ctx, server, media_id).await
                }
                _ => passthrough(&state, req).await,
            }
        }
        // Everything else passes through unchanged.
        _ => passthrough(&state, req).await,
    }
}

/// Delete a logged-out device's store directory, and its user's directory
/// if that is left empty.  Moved aside first, so that nothing still
/// holding the device's (now unlinked) databases recreates files in it.
pub(crate) fn forget_store(dir: &std::path::Path) {
    let Some(parent) = dir.parent() else { return };
    let aside = parent.join(format!(
        ".forgotten-{}",
        dir.file_name()
            .map(|n| n.to_string_lossy())
            .unwrap_or_default()
    ));
    let result = std::fs::rename(dir, &aside).and_then(|()| std::fs::remove_dir_all(&aside));
    match result {
        Ok(()) => {
            tracing::info!(store = %dir.display(), "deleted the logged-out device's store");
            let _ = std::fs::remove_dir(parent);
        }
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
        Err(e) => {
            tracing::warn!(store = %dir.display(), "could not delete the logged-out device's store: {e}")
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn request(uri: &str, authorization: Option<&str>) -> Request {
        let mut builder = Request::builder().uri(uri);
        if let Some(value) = authorization {
            builder = builder.header(header::AUTHORIZATION, value);
        }
        builder.body(axum::body::Body::empty()).unwrap()
    }

    #[test]
    fn bearer_token_from_header_or_query() {
        let req = request("/_matrix/client/r0/sync", Some("Bearer syt_abc"));
        assert_eq!(bearer_token(&req).as_deref(), Some("syt_abc"));

        // Legacy clients pass the token in the query string.
        let req = request("/_matrix/client/r0/sync?timeout=0&access_token=syt_q", None);
        assert_eq!(bearer_token(&req).as_deref(), Some("syt_q"));

        // The header wins when both are present.
        let req = request("/sync?access_token=query", Some("Bearer header"));
        assert_eq!(bearer_token(&req).as_deref(), Some("header"));
    }

    fn with_host(host: Option<&str>) -> Request {
        let mut builder = Request::builder().uri("/_matrix/client/versions");
        if let Some(host) = host {
            builder = builder.header(header::HOST, host);
        }
        builder.body(axum::body::Body::empty()).unwrap()
    }

    #[test]
    fn requests_to_this_machine_are_ours() {
        for host in [
            None,
            Some("127.0.0.1:8010"),
            Some("127.0.0.1"),
            Some("[::1]:8010"),
            Some("localhost:8010"),
            Some("LOCALHOST"),
            Some("nnmatrix.localhost:8010"),
            // Addresses cannot be rebound, whatever network they are on.
            Some("192.168.1.5:8010"),
            Some("[fe80::1]:8010"),
        ] {
            assert_eq!(foreign_host(&with_host(host)), None, "{host:?}");
        }
    }

    #[test]
    fn requests_to_other_names_are_refused() {
        for host in [
            "evil.example:8010",
            "evil.example",
            "localhost.evil.example:8010",
            "127.0.0.1.evil.example",
            "my-laptop:8010",
        ] {
            assert_eq!(
                foreign_host(&with_host(Some(host))).as_deref(),
                Some(host),
                "{host}"
            );
        }
        // An absolute-form URI does not get around it either.
        let req = Request::builder()
            .uri("http://evil.example:8010/_nnmatrix/status")
            .body(axum::body::Body::empty())
            .unwrap();
        assert_eq!(foreign_host(&req).as_deref(), Some("evil.example:8010"));
    }

    #[test]
    fn paths_reach_the_homeserver_as_routed() {
        for path in [
            "/",
            "/_matrix/client/r0/sync",
            "/_matrix/client/r0/rooms/!abc%3Aexample.org/send/m.room.message/1-2",
            "/_matrix/client/v3/rooms/%21abc%3Aexample.org/event/%24a%2Fb",
            "/_matrix/client/v1/media/download/example.org/abcd/cat%20pic.png",
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/..x",
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/a.b",
            "/_nnmatrix/status",
        ] {
            assert!(path_reaches_upstream(path), "{path}");
        }
        for path in [
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/x/../1",
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/x/%2E%2e/1",
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/x/.%2e/1",
            "/_matrix/client/r0/rooms/!a%3Ab/./send/m.room.message/1",
            "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/..",
            "/_matrix/client/r0/x/../sync",
            "/_matrix/client/r0/rooms/!a%3Ab/send\\m.room.message\\1",
        ] {
            assert!(!path_reaches_upstream(path), "{path}");
        }
    }

    #[test]
    fn bearer_token_absent_or_unusable() {
        assert_eq!(bearer_token(&request("/sync", None)), None);
        assert_eq!(bearer_token(&request("/sync?timeout=0", None)), None);
        // Other auth schemes are not access tokens.
        assert_eq!(
            bearer_token(&request("/sync", Some("Basic dXNlcjpwYXNz"))),
            None
        );
        // A parameter that merely ends in the same name is not the token.
        assert_eq!(
            bearer_token(&request("/sync?not_access_token=x", None)),
            None
        );
    }
}
