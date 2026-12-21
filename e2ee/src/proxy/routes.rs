use axum::http::Method;
use percent_encoding::percent_decode_str;

/// Classification of an incoming request path. Matching is agnostic to the
/// Matrix version segment (r0 | v1 | v3 | v5 | unstable) because nnmatrix mixes
/// r0, v3, and v1 endpoints.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Route {
    Login,
    Sync,
    /// Sliding sync: MSC4186 (simplified), unstable form, which the proxy
    /// handles (see `crate::crypto::sss`).
    SlidingSync,
    /// Other sliding sync endpoints (MSC4186's stable `v4`, the original
    /// MSC3575), which the proxy does not handle yet. Their to-device
    /// extension carries room keys, which would be lost to the proxy if
    /// passed through.
    UnsupportedSlidingSync,
    /// GET /versions: the proxy adds what it supports.
    Versions,
    /// POST /logout or /logout/all: once the homeserver has logged the
    /// token out, its session is dropped.
    Logout,
    /// PUT of something that names media in the clear (a profile avatar,
    /// a room's m.room.avatar state): media the proxy encrypted is
    /// uploaded again in the clear first.  FIELD is the body's media field.
    PlaintextMedia {
        field: &'static str,
    },
    Send {
        room_id: String,
        event_type: String,
        txn_id: String,
    },
    Messages {
        room_id: String,
    },
    Context {
        room_id: String,
    },
    RoomEvent {
        room_id: String,
    },
    /// GET of a room's relations (edits, thread replies...) or threads:
    /// chunks of events, decrypted like /messages.
    Relations {
        room_id: String,
    },
    /// GET /notifications: events from any room, each tagged with its room_id.
    Notifications,
    MediaUpload,
    MediaDownload {
        server: String,
        media_id: String,
        /// true for /_matrix/client/v1/media/download (Bearer present),
        /// false for legacy /_matrix/media/*/download (no Bearer).
        authenticated: bool,
    },
    /// GET of a thumbnail (authenticated or legacy path): the homeserver
    /// cannot make one of encrypted media, so for those the proxy serves the
    /// decrypted original.
    MediaThumbnail {
        server: String,
        media_id: String,
        authenticated: bool,
    },
    Admin(String),
    /// Not a send or an upload the proxy handles (another method, version
    /// prefix or shape than nnmatrix uses), but one a homeserver may take for
    /// one: passed through, it would carry plaintext there.
    Refused,
    Passthrough,
}

fn dec(s: &str) -> String {
    percent_decode_str(s).decode_utf8_lossy().into_owned()
}

pub fn classify(method: &Method, path: &str) -> Route {
    match classify_exactly(method, path) {
        Route::Passthrough if may_read_as_send_or_upload(path) => Route::Refused,
        route => route,
    }
}

/// Might a homeserver take `path` for a send into a room or a media upload?
/// Synapse also routes `POST .../send/{type}` and an `api/v1` prefix; some
/// reverse proxies in front of it decode percent-escapes, resolve dot
/// segments, read `\` as `/` or merge repeated slashes before routing or
/// forwarding. So look at the path as the most liberal of them would.
fn may_read_as_send_or_upload(path: &str) -> bool {
    let decoded = percent_decode_str(path)
        .decode_utf8_lossy()
        .replace('\\', "/");
    let mut segments: Vec<&str> = Vec::new();
    for segment in decoded.split('/') {
        match segment {
            "" | "." => {}
            ".." => {
                segments.pop();
            }
            segment => segments.push(segment),
        }
    }
    let send = segments
        .windows(3)
        .any(|window| window[0] == "rooms" && window[2] == "send");
    // /_matrix/media/{version}/upload, and /upload/{server}/{media ID}.
    let upload = segments.starts_with(&["_matrix", "media"]) && segments.get(3) == Some(&"upload");
    send || upload
}

fn classify_exactly(method: &Method, path: &str) -> Route {
    let segments: Vec<&str> = path.trim_start_matches('/').split('/').collect();

    if let Some(rest) = path.strip_prefix("/_nnmatrix/") {
        return Route::Admin(rest.to_owned());
    }
    if path == "/_nnmatrix" {
        return Route::Admin(String::new());
    }

    match segments.as_slice() {
        ["_matrix", "client", _v, "login"] if method == Method::POST => Route::Login,
        ["_matrix", "client", _v, "sync"] if method == Method::GET => Route::Sync,
        [
            "_matrix",
            "client",
            "unstable",
            "org.matrix.simplified_msc3575",
            "sync",
        ] if method == Method::POST => Route::SlidingSync,
        [
            "_matrix",
            "client",
            "unstable",
            "org.matrix.simplified_msc3575" | "org.matrix.msc3575",
            "sync",
        ]
        | ["_matrix", "client", "v4" | "v5", "sync"] => Route::UnsupportedSlidingSync,
        ["_matrix", "client", "versions"] if method == Method::GET => Route::Versions,
        ["_matrix", "client", _v, "logout"] | ["_matrix", "client", _v, "logout", "all"]
            if method == Method::POST =>
        {
            Route::Logout
        }
        ["_matrix", "client", _v, "profile", _user, "avatar_url"] if method == Method::PUT => {
            Route::PlaintextMedia {
                field: "avatar_url",
            }
        }
        [
            "_matrix",
            "client",
            _v,
            "rooms",
            _room,
            "state",
            "m.room.avatar",
        ]
        | [
            "_matrix",
            "client",
            _v,
            "rooms",
            _room,
            "state",
            "m.room.avatar",
            "",
        ] if method == Method::PUT => Route::PlaintextMedia { field: "url" },
        [
            "_matrix",
            "client",
            _v,
            "rooms",
            room,
            "send",
            event_type,
            txn,
        ] if method == Method::PUT => Route::Send {
            room_id: dec(room),
            event_type: dec(event_type),
            txn_id: dec(txn),
        },
        ["_matrix", "client", _v, "rooms", room, "messages"] if method == Method::GET => {
            Route::Messages { room_id: dec(room) }
        }
        ["_matrix", "client", _v, "rooms", room, "context", _event] if method == Method::GET => {
            Route::Context { room_id: dec(room) }
        }
        ["_matrix", "client", _v, "rooms", room, "event", _event] if method == Method::GET => {
            Route::RoomEvent { room_id: dec(room) }
        }
        ["_matrix", "client", _v, "rooms", room, "relations", _, ..]
        | ["_matrix", "client", _v, "rooms", room, "threads"]
            if method == Method::GET =>
        {
            Route::Relations { room_id: dec(room) }
        }
        ["_matrix", "client", _v, "notifications"] if method == Method::GET => Route::Notifications,
        ["_matrix", "media", _v, "upload"] if method == Method::POST => Route::MediaUpload,
        [
            "_matrix",
            "client",
            _v,
            "media",
            "download",
            server,
            media_id,
            ..,
        ] if method == Method::GET => Route::MediaDownload {
            server: dec(server),
            media_id: dec(media_id),
            authenticated: true,
        },
        [
            "_matrix",
            "client",
            _v,
            "media",
            "thumbnail",
            server,
            media_id,
            ..,
        ] if method == Method::GET => Route::MediaThumbnail {
            server: dec(server),
            media_id: dec(media_id),
            authenticated: true,
        },
        ["_matrix", "media", _v, "thumbnail", server, media_id, ..] if method == Method::GET => {
            Route::MediaThumbnail {
                server: dec(server),
                media_id: dec(media_id),
                authenticated: false,
            }
        }
        ["_matrix", "media", _v, "download", server, media_id, ..] if method == Method::GET => {
            Route::MediaDownload {
                server: dec(server),
                media_id: dec(media_id),
                authenticated: false,
            }
        }
        _ => Route::Passthrough,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classify_core_routes() {
        assert_eq!(
            classify(&Method::POST, "/_matrix/client/r0/login"),
            Route::Login
        );
        assert_eq!(
            classify(&Method::GET, "/_matrix/client/v3/sync"),
            Route::Sync
        );
        assert_eq!(
            classify(
                &Method::PUT,
                "/_matrix/client/r0/rooms/!abc%3Aexample.org/send/m.room.message/1-123"
            ),
            Route::Send {
                room_id: "!abc:example.org".into(),
                event_type: "m.room.message".into(),
                txn_id: "1-123".into(),
            }
        );
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/client/v1/media/download/example.org/abcd/file.jpg"
            ),
            Route::MediaDownload {
                server: "example.org".into(),
                media_id: "abcd".into(),
                authenticated: true,
            }
        );
        assert_eq!(
            classify(&Method::GET, "/_matrix/media/r0/download/example.org/abcd"),
            Route::MediaDownload {
                server: "example.org".into(),
                media_id: "abcd".into(),
                authenticated: false,
            }
        );
        // GET /login (flows) is NOT intercepted.
        assert_eq!(
            classify(&Method::GET, "/_matrix/client/r0/login"),
            Route::Passthrough
        );
        // /versions gets the proxy's flags added.
        assert_eq!(
            classify(&Method::GET, "/_matrix/client/versions"),
            Route::Versions
        );
        // Relations and threads are decrypted like messages.
        for path in [
            "/_matrix/client/v1/rooms/!r%3Ax/relations/%24e/m.replace",
            "/_matrix/client/v1/rooms/!r%3Ax/relations/%24e/m.thread/m.room.message",
            "/_matrix/client/v1/rooms/!r%3Ax/threads",
        ] {
            assert_eq!(
                classify(&Method::GET, path),
                Route::Relations {
                    room_id: "!r:x".into()
                },
                "{path}"
            );
        }
        // Sliding sync: the unstable MSC4186 endpoint is handled, others are
        // refused rather than passed through.
        assert_eq!(
            classify(
                &Method::POST,
                "/_matrix/client/unstable/org.matrix.simplified_msc3575/sync"
            ),
            Route::SlidingSync
        );
        for path in [
            "/_matrix/client/v4/sync",
            "/_matrix/client/unstable/org.matrix.msc3575/sync",
        ] {
            assert_eq!(
                classify(&Method::POST, path),
                Route::UnsupportedSlidingSync,
                "{path}"
            );
        }
    }

    #[test]
    fn classify_event_fetching_routes() {
        let room = "!abc:example.org".to_owned();
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/client/r0/rooms/!abc%3Aexample.org/messages"
            ),
            Route::Messages {
                room_id: room.clone()
            }
        );
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/client/v3/rooms/%21abc%3Aexample.org/context/%24event"
            ),
            Route::Context {
                room_id: room.clone()
            }
        );
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/client/v3/rooms/%21abc%3Aexample.org/event/%24event"
            ),
            Route::RoomEvent { room_id: room }
        );
        // nnmatrix asks for r0; the endpoint exists as v3 too.
        for version in ["r0", "v3"] {
            assert_eq!(
                classify(
                    &Method::GET,
                    &format!("/_matrix/client/{version}/notifications")
                ),
                Route::Notifications
            );
        }
    }

    #[test]
    fn classify_is_method_sensitive() {
        // The same paths with other methods are different endpoints (or
        // nothing at all) and must pass through untouched.
        for (method, path) in [
            (Method::POST, "/_matrix/client/v3/sync"),
            (Method::POST, "/_matrix/client/r0/notifications"),
            (Method::POST, "/_matrix/client/r0/rooms/!a%3Ab/messages"),
            (
                Method::POST,
                "/_matrix/client/v1/media/download/example.org/abcd",
            ),
        ] {
            assert_eq!(
                classify(&method, path),
                Route::Passthrough,
                "{method} {path}"
            );
        }
        // Except where they would carry content to encrypt: those are
        // turned away.
        for (method, path) in [
            (
                Method::GET,
                "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/1",
            ),
            (Method::GET, "/_matrix/media/r0/upload"),
        ] {
            assert_eq!(classify(&method, path), Route::Refused, "{method} {path}");
        }
    }

    #[test]
    fn what_a_homeserver_may_take_for_a_send_or_upload_is_refused() {
        for (method, path) in [
            // Synapse's legacy send, without a transaction ID ...
            (
                Method::POST,
                "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message",
            ),
            // ... and its api/v1 prefix.
            (
                Method::PUT,
                "/_matrix/client/api/v1/rooms/!a%3Ab/send/m.room.message/1",
            ),
            (
                Method::PUT,
                "/_matrix/client/r0/rooms/!a%3Ab/send/m.room.message/1/",
            ),
            // What a reverse proxy may normalize into a send or an upload.
            (
                Method::PUT,
                "/_matrix//client/r0/rooms/!a%3Ab/send/m.room.message/1",
            ),
            (
                Method::PUT,
                "/_matrix/client/r0/rooms/!a%3Ab/send%2Fm.room.message%2F1",
            ),
            (
                Method::PUT,
                "/_matrix/client/r0/rooms/!a%3Ab/%73end/m.room.message/1",
            ),
            (
                Method::PUT,
                "/_matrix/client/r0/rooms/!a%3Ab/x/../send/m.room.message/1",
            ),
            (Method::POST, "//_matrix//media//v3//upload"),
            (Method::POST, "/_matrix/media/v3/upload/"),
            // Asynchronous uploads (PUT to a reserved media ID).
            (Method::PUT, "/_matrix/media/v3/upload/example.org/abcd"),
        ] {
            assert_eq!(classify(&method, path), Route::Refused, "{method} {path}");
        }
        // Nothing else that merely mentions the words.
        for (method, path) in [
            (Method::POST, "/_matrix/client/v3/keys/upload"),
            (Method::POST, "/_matrix/client/v3/keys/signatures/upload"),
            (Method::PUT, "/_matrix/client/v3/sendToDevice/m.room_key/1"),
            (
                Method::PUT,
                "/_matrix/client/v3/rooms/!a%3Ab/state/m.room.topic/send",
            ),
            (
                Method::GET,
                "/_matrix/client/v3/rooms/!a%3Ab/event/%24send%2Fx",
            ),
            (Method::POST, "/_matrix/media/v1/create"),
            (
                Method::GET,
                "/_matrix/media/v3/thumbnail/example.org/upload",
            ),
        ] {
            assert_ne!(classify(&method, path), Route::Refused, "{method} {path}");
        }
    }

    #[test]
    fn classify_media_and_admin_routes() {
        for version in ["r0", "v3"] {
            assert_eq!(
                classify(&Method::POST, &format!("/_matrix/media/{version}/upload")),
                Route::MediaUpload
            );
        }
        // A trailing file name on a download does not change the media ID.
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/media/v3/download/example.org/abcd/cat%20pic.png"
            ),
            Route::MediaDownload {
                server: "example.org".into(),
                media_id: "abcd".into(),
                authenticated: false,
            }
        );
        // Thumbnails are, to stand in for those of encrypted media.
        for (path, authenticated) in [
            ("/_matrix/media/r0/thumbnail/example.org/abcd", false),
            (
                "/_matrix/client/v1/media/thumbnail/example.org/abcd?width=64",
                true,
            ),
        ] {
            assert_eq!(
                classify(&Method::GET, path.split('?').next().unwrap()),
                Route::MediaThumbnail {
                    server: "example.org".into(),
                    media_id: "abcd".into(),
                    authenticated,
                },
                "{path}"
            );
        }
        // Incomplete download paths are not intercepted.
        assert_eq!(
            classify(
                &Method::GET,
                "/_matrix/client/v1/media/download/example.org"
            ),
            Route::Passthrough
        );

        assert_eq!(
            classify(&Method::GET, "/_nnmatrix/status"),
            Route::Admin("status".into())
        );
        assert_eq!(
            classify(&Method::POST, "/_nnmatrix/verify/abc/confirm"),
            Route::Admin("verify/abc/confirm".into())
        );
        assert_eq!(
            classify(&Method::GET, "/_nnmatrix"),
            Route::Admin(String::new())
        );
        // Only the exact prefix is the admin API.
        assert_eq!(
            classify(&Method::GET, "/_nnmatrixx/status"),
            Route::Passthrough
        );
    }

    #[test]
    fn classify_unrelated_paths() {
        for path in [
            "/",
            "",
            "/_matrix/client/r0/rooms/!a%3Ab/state/m.room.topic",
            "/_matrix/client/r0/sync/extra",
            "/_matrix/federation/v1/version",
            "/.well-known/matrix/client",
        ] {
            for method in [Method::GET, Method::PUT, Method::POST] {
                assert_eq!(
                    classify(&method, path),
                    Route::Passthrough,
                    "{method} {path}"
                );
            }
        }
    }
}
