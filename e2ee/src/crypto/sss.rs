//! Sliding sync: MSC4186 ("simplified sliding sync") in its unstable form,
//! `POST /_matrix/client/unstable/org.matrix.simplified_msc3575/sync`, as
//! Tuwunel and Synapse serve it.
//!
//! The proxy owns the end-to-end encryption side of the connection: it
//! enables the `to_device` and `e2ee` extensions on every request (they are
//! not sticky), keeps the to-device position itself (acknowledged with
//! `since`, independently of `pos`), feeds both into the OlmMachine, and
//! takes them out of the response, so the client never sees (and cannot
//! acknowledge and lose) room keys.  It asks for the room state it needs in
//! every list and room subscription, and decrypts the rooms' timelines.

use std::path::{Path, PathBuf};
use std::sync::Arc;

use anyhow::Context as _;
use axum::extract::Request;
use axum::http::header;
use axum::response::Response;
use ruma::OwnedRoomId;
use serde_json::{Value, json};

use crate::crypto::machine;
use crate::crypto::rooms;
use crate::crypto::sync::{is_unknown_token, query_param, receive_sync_changes};
use crate::error::ProxyError;
use crate::proxy::AppState;
use crate::proxy::intercept::raw_response;
use crate::session::AccountContext;

/// The `unstable_features` flag of `/versions` by which the proxy says it
/// handles sliding sync (see `crate::proxy::intercept`).
pub const CAPABILITY: &str = "io.github.bhwdev.nnmatrix.e2ee.sss";

/// The largest sliding sync request body accepted.
const MAX_BODY: usize = 1024 * 1024;

/// How many to-device events to ask for at a time.
const TO_DEVICE_LIMIT: u64 = 100;

/// The room state the proxy needs, put into every list's and room
/// subscription's `required_state`: whether a room is encrypted (or its
/// messages would be sent in the clear), its history visibility (who gets
/// room keys), its creation and power levels, and the user's own membership.
const REQUIRED_STATE: [(&str, &str); 5] = [
    ("m.room.encryption", ""),
    ("m.room.history_visibility", ""),
    ("m.room.create", ""),
    ("m.room.power_levels", ""),
    ("m.room.member", "$ME"),
];

/// Name of the file, in an account's store directory, holding the to-device
/// position of its sliding sync connections.
const SINCE_FILE: &str = "sliding-sync-to-device-since";

/// Intercept a sliding sync request: rewrite it, forward it, feed the
/// encryption extensions into the OlmMachine before the client gets the
/// response, and return the response with the rooms' timelines decrypted.
pub async fn handle_sliding_sync(
    state: &AppState,
    ctx: Arc<AccountContext>,
    req: Request,
) -> Result<Response, ProxyError> {
    let path_and_query = req
        .uri()
        .path_and_query()
        .map(|pq| pq.as_str().to_owned())
        .unwrap_or_else(|| "/".to_owned());
    let pos = query_param(req.uri().query().unwrap_or_default(), "pos");
    let bytes = axum::body::to_bytes(req.into_body(), MAX_BODY)
        .await
        .map_err(|e| ProxyError::BadRequest(format!("nnmatrix-e2ee: unreadable body: {e}")))?;
    let mut request: Value = if bytes.is_empty() {
        json!({})
    } else {
        serde_json::from_slice(&bytes).map_err(|e| {
            ProxyError::BadRequest(format!("nnmatrix-e2ee: sliding sync body is not JSON: {e}"))
        })?
    };

    let since_file = since_file(state, &ctx);
    let since = read_since(&since_file);
    rewrite_request(&mut request, since.as_deref());

    if pos.is_none() {
        // A new connection: device list changes since the last one are not
        // sent (the e2ee extension only reports them relative to a `pos`), so
        // query every tracked user's devices again.
        ctx.olm
            .mark_all_tracked_users_as_dirty()
            .await
            .context("mark_all_tracked_users_as_dirty failed")?;
    }

    // Listen before looking, so a repair that becomes possible while the
    // upstream request is pending is not missed.
    let repair_ready = ctx.repairs.woken();
    tokio::pin!(repair_ready);
    repair_ready.as_mut().enable();

    let upstream_request = state
        .upstream()
        .http
        .post(state.upstream().url(&path_and_query))
        .bearer_auth(&ctx.token)
        .json(&request)
        .send();
    let upstream_resp = match &pos {
        // A request with a position long-polls upstream, possibly for long.
        // If a placeholder can be repaired meanwhile, answer at once: the
        // client may send the same position again.
        Some(pos) => {
            if ctx.repairs.has_ready() {
                return repair_only_response(&ctx, pos).await;
            }
            tokio::select! {
                response = upstream_request => response?,
                () = &mut repair_ready => return repair_only_response(&ctx, pos).await,
            }
        }
        None => upstream_request.await?,
    };

    let status = upstream_resp.status();
    let content_type = upstream_resp.headers().get(header::CONTENT_TYPE).cloned();
    let bytes = upstream_resp.bytes().await?;
    if !status.is_success() {
        // M_UNKNOWN_POS and the like are the client's to handle.
        if is_unknown_token(status, &bytes) {
            tracing::info!(user_id = %ctx.user_id, "access token invalidated; evicting session");
            state.sessions.remove(&ctx).await;
        }
        return raw_response(status.as_u16(), content_type, bytes.to_vec());
    }

    let mut body: Value =
        serde_json::from_slice(&bytes).context("sliding sync response is not valid JSON")?;

    let to_device_events = receive_sync_changes(&ctx, &encryption_changes(&body)).await?;
    // Only once those are in the store is their position acknowledged.
    if let Some(next) = body
        .pointer("/extensions/to_device/next_batch")
        .and_then(Value::as_str)
    {
        write_since(&since_file, next).context("failed to keep the to-device position")?;
    }
    strip_extensions(&mut body);

    process_rooms(&ctx, &mut body).await;
    crate::crypto::repair::inject_sliding(&ctx, &mut body).await;

    tokio::spawn({
        let ctx = ctx.clone();
        async move {
            machine::pump(&ctx).await;
            if to_device_events > 0 {
                crate::crypto::backup::take_up_sent_key(&ctx).await;
            }
        }
    });

    let bytes = serde_json::to_vec(&body).context("failed to re-serialize sync response")?;
    raw_response(200, content_type, bytes)
}

/// Make the request ask for what the proxy needs: the encryption extensions
/// (replacing whatever the client asked for: they are the proxy's), and the
/// room state of `REQUIRED_STATE` in every list and room subscription.
fn rewrite_request(request: &mut Value, since: Option<&str>) {
    let Some(request) = request.as_object_mut() else {
        return;
    };
    let extensions = request.entry("extensions").or_insert_with(|| json!({}));
    if !extensions.is_object() {
        *extensions = json!({});
    }
    let extensions = extensions.as_object_mut().expect("an object");
    let mut to_device = json!({ "enabled": true, "limit": TO_DEVICE_LIMIT });
    if let Some(since) = since {
        to_device["since"] = since.into();
    }
    extensions.insert("to_device".to_owned(), to_device);
    extensions.insert("e2ee".to_owned(), json!({ "enabled": true }));

    for key in ["lists", "room_subscriptions"] {
        if let Some(entries) = request.get_mut(key).and_then(Value::as_object_mut) {
            for entry in entries.values_mut() {
                add_required_state(entry);
            }
        }
    }
}

/// Add `REQUIRED_STATE` to an entry's `required_state`, after what it asks
/// for, in a fixed order and without repeats, so that the same request asks
/// for the same state each time (servers compare it to tell a changed
/// configuration).
fn add_required_state(entry: &mut Value) {
    let Some(entry) = entry.as_object_mut() else {
        return;
    };
    let required = entry.entry("required_state").or_insert_with(|| json!([]));
    let Some(required) = required.as_array_mut() else {
        return;
    };
    for (event_type, state_key) in REQUIRED_STATE {
        let pair = json!([event_type, state_key]);
        let covered = required.iter().any(|existing| {
            existing == &pair
                || (existing[0] == event_type && existing[1] == "*")
                || (existing[0] == "*" && existing[1] == "*")
        });
        if !covered {
            required.push(pair);
        }
    }
}

/// The encryption-relevant parts of a sliding sync response, shaped as the
/// /v3/sync fields `receive_sync_changes` reads.
fn encryption_changes(body: &Value) -> Value {
    let mut changes = json!({
        "to_device": {
            "events": body
                .pointer("/extensions/to_device/events")
                .cloned()
                .unwrap_or_else(|| json!([])),
        },
    });
    if let Some(e2ee) = body.pointer("/extensions/e2ee").and_then(Value::as_object) {
        for key in [
            "device_lists",
            "device_one_time_keys_count",
            "device_unused_fallback_key_types",
        ] {
            if let Some(value) = e2ee.get(key) {
                changes[key] = value.clone();
            }
        }
    }
    changes
}

/// Take the proxy's extensions out of a response.
fn strip_extensions(body: &mut Value) {
    if let Some(extensions) = body.get_mut("extensions").and_then(Value::as_object_mut) {
        extensions.remove("to_device");
        extensions.remove("e2ee");
    }
}

/// Track the rooms' state and membership, decrypt their timelines, and
/// correct the unread counts of encrypted rooms.
async fn process_rooms(ctx: &Arc<AccountContext>, body: &mut Value) {
    if let Some(events) = body
        .pointer("/extensions/account_data/global")
        .and_then(Value::as_array)
    {
        crate::crypto::counts::note_account_data(ctx, events);
    }
    crate::crypto::counts::fetch_push_rules_if_unknown(ctx);
    let receipts = body
        .pointer("/extensions/receipts/rooms")
        .cloned()
        .unwrap_or_default();
    let Some(rooms_value) = body.get_mut("rooms").and_then(Value::as_object_mut) else {
        return;
    };
    for (room_id, room) in rooms_value.iter_mut() {
        let Ok(room_id) = room_id.parse::<OwnedRoomId>() else {
            continue;
        };
        match membership(room) {
            Membership::Joined => ctx.rooms.note_joined(&room_id, None),
            Membership::Left => ctx.rooms.note_left(&room_id),
            Membership::Other => {}
        }
        if let Some(events) = room.get("required_state").and_then(Value::as_array) {
            rooms::scan_state_events(ctx, &room_id, events).await;
        }
        if let Some(events) = room.get("timeline").and_then(Value::as_array) {
            rooms::scan_state_events(ctx, &room_id, events).await;
        }
        if let Some(events) = room.get_mut("timeline").and_then(Value::as_array_mut) {
            crate::crypto::decrypt::decrypt_events(ctx, &room_id, events).await;
        }
        if let Some(count) = room.get("joined_count").and_then(Value::as_u64) {
            ctx.counts.note_member_count(&room_id, count);
        }
        let timeline = room
            .get("timeline")
            .and_then(Value::as_array)
            .cloned()
            .unwrap_or_default();
        let room_receipts: Vec<Value> = receipts
            .get(room_id.as_str())
            .map(|event| vec![event["content"].clone()])
            .unwrap_or_default();
        crate::crypto::counts::count_room(ctx, &room_id, &timeline, &room_receipts, room).await;
    }
}

enum Membership {
    Joined,
    Left,
    /// Invited, knocked, or not said.
    Other,
}

/// What a room entry says of the user's membership: Tuwunel says it in
/// `membership`; otherwise an invite comes as stripped state, and a room
/// with a timeline or state is one the user is in.
fn membership(room: &Value) -> Membership {
    match room.get("membership").and_then(Value::as_str) {
        Some("join") => Membership::Joined,
        Some("leave" | "ban") => Membership::Left,
        Some(_) => Membership::Other,
        None if room.get("invite_state").is_some() || room.get("stripped_state").is_some() => {
            Membership::Other
        }
        None if room.get("timeline").is_some() || room.get("required_state").is_some() => {
            Membership::Joined
        }
        None => Membership::Other,
    }
}

/// Answer with nothing but placeholder repairs, at the client's own `pos`:
/// nothing from upstream was consumed, so asking again from there resumes
/// exactly where this request stood.
async fn repair_only_response(
    ctx: &Arc<AccountContext>,
    pos: &str,
) -> Result<Response, ProxyError> {
    let mut body = json!({ "pos": pos, "rooms": {}, "extensions": {} });
    crate::crypto::repair::inject_sliding(ctx, &mut body).await;
    let bytes = serde_json::to_vec(&body).context("failed to serialize sync response")?;
    raw_response(
        200,
        Some(header::HeaderValue::from_static("application/json")),
        bytes,
    )
}

fn since_file(state: &AppState, ctx: &AccountContext) -> PathBuf {
    machine::account_store_dir(&state.config, &ctx.user_id, &ctx.device_id).join(SINCE_FILE)
}

fn read_since(path: &Path) -> Option<String> {
    let text = std::fs::read_to_string(path).ok()?;
    let since = text.trim();
    (!since.is_empty()).then(|| since.to_owned())
}

fn write_since(path: &Path, since: &str) -> anyhow::Result<()> {
    let tmp = path.with_extension("tmp");
    std::fs::write(&tmp, since).with_context(|| format!("failed to write {}", tmp.display()))?;
    std::fs::rename(&tmp, path).with_context(|| format!("failed to write {}", path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn requests_ask_for_what_the_proxy_needs() {
        let mut request = json!({
            "lists": { "all": { "ranges": [[0, 99]], "timeline_limit": 1,
                                "required_state": [["m.room.name", ""], ["m.room.encryption", ""]] } },
            "room_subscriptions": { "!r:x": { "timeline_limit": 20 } },
            "extensions": {
                "to_device": { "enabled": true, "since": "client's" },
                "e2ee": { "enabled": false },
                "receipts": { "enabled": true },
            },
        });
        rewrite_request(&mut request, Some("ours"));
        // The proxy's extensions replace the client's; others stay.
        assert_eq!(
            request["extensions"]["to_device"],
            json!({ "enabled": true, "limit": 100, "since": "ours" })
        );
        assert_eq!(request["extensions"]["e2ee"], json!({ "enabled": true }));
        assert_eq!(
            request["extensions"]["receipts"],
            json!({ "enabled": true })
        );
        // Required state: the client's first, then the proxy's, no repeats.
        let required = request["lists"]["all"]["required_state"]
            .as_array()
            .unwrap();
        assert_eq!(required[0], json!(["m.room.name", ""]));
        assert_eq!(required[1], json!(["m.room.encryption", ""]));
        assert_eq!(required.len(), 6);
        assert!(required.contains(&json!(["m.room.member", "$ME"])));
        let subscribed = request["room_subscriptions"]["!r:x"]["required_state"]
            .as_array()
            .unwrap();
        assert_eq!(subscribed.len(), 5);
        // The same request again asks for the same.
        let again = request.clone();
        rewrite_request(&mut request, Some("ours"));
        assert_eq!(request, again);
        // A wildcard covers a type.
        let mut wildcard = json!({ "lists": { "a": { "required_state": [["*", "*"]] } } });
        rewrite_request(&mut wildcard, None);
        assert_eq!(
            wildcard["lists"]["a"]["required_state"],
            json!([["*", "*"]])
        );
        assert!(wildcard["extensions"]["to_device"].get("since").is_none());
    }

    #[test]
    fn encryption_changes_are_shaped_for_receive_sync_changes() {
        let body = json!({
            "extensions": {
                "to_device": { "next_batch": "5", "events": [{ "type": "m.dummy" }] },
                "e2ee": { "device_lists": { "changed": ["@a:x"] },
                          "device_one_time_keys_count": { "signed_curve25519": 50 } },
            },
        });
        let changes = encryption_changes(&body);
        assert_eq!(changes["to_device"]["events"][0]["type"], "m.dummy");
        assert_eq!(changes["device_lists"]["changed"][0], "@a:x");
        assert_eq!(
            changes["device_one_time_keys_count"]["signed_curve25519"],
            50
        );
        // Absent counts stay absent (unchanged, not zero).
        assert!(changes.get("device_unused_fallback_key_types").is_none());
        let empty = encryption_changes(&json!({ "pos": "1" }));
        assert_eq!(empty, json!({ "to_device": { "events": [] } }));

        let mut body = body;
        strip_extensions(&mut body);
        assert_eq!(body["extensions"], json!({}));
    }

    #[test]
    fn membership_from_tuwunel_or_shape() {
        let joined = |room| matches!(membership(&room), Membership::Joined);
        let left = |room| matches!(membership(&room), Membership::Left);
        assert!(joined(json!({ "membership": "join" })));
        assert!(left(json!({ "membership": "ban" })));
        assert!(joined(json!({ "timeline": [] })));
        assert!(!joined(json!({ "invite_state": [] })));
        assert!(!joined(json!({ "membership": "invite", "timeline": [] })));
    }

    #[test]
    fn since_survives_in_a_file() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join(SINCE_FILE);
        assert_eq!(read_since(&path), None);
        write_since(&path, "42").unwrap();
        assert_eq!(read_since(&path).as_deref(), Some("42"));
    }
}
