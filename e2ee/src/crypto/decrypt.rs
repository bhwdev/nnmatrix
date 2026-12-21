use std::sync::Arc;

use matrix_sdk_common::deserialized_responses::{UnableToDecryptReason, WithheldCode};
use matrix_sdk_crypto::RoomEventDecryptionResult;
use matrix_sdk_crypto::types::events::room::encrypted::EncryptedEvent;
use ruma::serde::Raw;
use ruma::{OwnedRoomId, RoomId};
use serde_json::{Value, json};

use crate::crypto::{machine, repair, rooms};
use crate::session::AccountContext;

/// Whether a placeholder emitted for an undecryptable event can later be
/// replaced in the client (see `repair`).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Placeholder {
    /// The event goes into a room timeline the client keeps: remember it
    /// and repair it when its key arrives.
    Repairable,
    /// The event is shown somewhere edits do not reach (notifications).
    Final,
}

/// Rewrite a /sync response body in place: track room state, decrypt
/// m.room.encrypted timeline events, and append repairs for placeholders
/// whose keys have arrived since.
pub async fn process_sync_body(ctx: &Arc<AccountContext>, body: &mut Value) {
    if let Some(events) = body
        .pointer("/account_data/events")
        .and_then(Value::as_array)
    {
        crate::crypto::counts::note_account_data(ctx, events);
    }
    crate::crypto::counts::fetch_push_rules_if_unknown(ctx);
    if let Some(rooms_value) = body.get_mut("rooms") {
        for section in ["join", "leave"] {
            let Some(section_rooms) = rooms_value.get_mut(section).and_then(Value::as_object_mut)
            else {
                continue;
            };
            for (room_id_str, room) in section_rooms.iter_mut() {
                let Ok(room_id) = room_id_str.parse::<OwnedRoomId>() else {
                    continue;
                };
                if section == "join" {
                    ctx.rooms
                        .note_joined(&room_id, room.get("unread_notifications"));
                } else {
                    ctx.rooms.note_left(&room_id);
                }
                if let Some(events) = room.pointer("/state/events").and_then(Value::as_array) {
                    rooms::scan_state_events(ctx, &room_id, events).await;
                }
                // State events can also arrive in the timeline section.
                if let Some(events) = room.pointer("/timeline/events").and_then(Value::as_array) {
                    rooms::scan_state_events(ctx, &room_id, events).await;
                }
                if let Some(events) = room
                    .pointer_mut("/timeline/events")
                    .and_then(Value::as_array_mut)
                {
                    decrypt_events(ctx, &room_id, events).await;
                }
                if section == "join" {
                    if let Some(count) = room
                        .pointer("/summary/m.joined_member_count")
                        .and_then(Value::as_u64)
                    {
                        ctx.counts.note_member_count(&room_id, count);
                    }
                    let timeline = room
                        .pointer("/timeline/events")
                        .and_then(Value::as_array)
                        .cloned()
                        .unwrap_or_default();
                    let receipts: Vec<Value> = room
                        .pointer("/ephemeral/events")
                        .and_then(Value::as_array)
                        .into_iter()
                        .flatten()
                        .filter(|event| event["type"] == "m.receipt")
                        .map(|event| event["content"].clone())
                        .collect();
                    crate::crypto::counts::count_room(ctx, &room_id, &timeline, &receipts, room)
                        .await;
                }
            }
        }
    }
    repair::inject(ctx, body).await;
}

/// Rewrite a GET /rooms/{id}/messages response body.
pub async fn process_messages_body(ctx: &Arc<AccountContext>, room_id: &RoomId, body: &mut Value) {
    if let Some(events) = body.get("state").and_then(Value::as_array) {
        rooms::scan_state_events(ctx, room_id, events).await;
    }
    if let Some(events) = body.get_mut("chunk").and_then(Value::as_array_mut) {
        decrypt_events(ctx, room_id, events).await;
    }
}

/// Rewrite a GET /rooms/{id}/context/{event} response body.
pub async fn process_context_body(ctx: &Arc<AccountContext>, room_id: &RoomId, body: &mut Value) {
    if let Some(events) = body.get("state").and_then(Value::as_array) {
        rooms::scan_state_events(ctx, room_id, events).await;
    }
    for key in ["events_before", "events_after"] {
        if let Some(events) = body.get_mut(key).and_then(Value::as_array_mut) {
            decrypt_events(ctx, room_id, events).await;
        }
    }
    if let Some(event) = body.get_mut("event") {
        decrypt_event(ctx, room_id, event, Placeholder::Repairable).await;
    }
}

/// Rewrite a GET /rooms/{id}/event/{event} response body (the body is the
/// event itself).
pub async fn process_event_body(ctx: &Arc<AccountContext>, room_id: &RoomId, body: &mut Value) {
    decrypt_event(ctx, room_id, body, Placeholder::Repairable).await;
}

/// Rewrite a GET /notifications response body. Unlike the per-room history
/// endpoints, notifications span rooms: each entry names its own room_id next
/// to the event. (Encrypted DMs notify on the m.room.encrypted envelope via
/// the `.m.rule.encrypted_room_one_to_one` push rule, so without this nnmatrix's
/// notifications buffer only ever sees ciphertext for them.)
pub async fn process_notifications_body(ctx: &Arc<AccountContext>, body: &mut Value) {
    let Some(notifications) = body.get_mut("notifications").and_then(Value::as_array_mut) else {
        return;
    };
    for notification in notifications {
        let Some(room_id) = notification
            .get("room_id")
            .and_then(Value::as_str)
            .and_then(|id| id.parse::<OwnedRoomId>().ok())
        else {
            continue;
        };
        if let Some(event) = notification.get_mut("event") {
            // The notifications buffer is not a room timeline: a later edit
            // would not find these entries.
            decrypt_event(ctx, &room_id, event, Placeholder::Final).await;
        }
    }
}

pub(crate) async fn decrypt_events(
    ctx: &Arc<AccountContext>,
    room_id: &RoomId,
    events: &mut [Value],
) {
    for event in events {
        decrypt_event(ctx, room_id, event, Placeholder::Repairable).await;
    }
}

/// What became of an attempt to decrypt one m.room.encrypted event.
pub(crate) enum Decryption {
    /// The plaintext event, ready for the client.
    Decrypted(Value),
    /// No usable key (yet).
    Undecryptable {
        reason: String,
        /// Why the sender's client did not send the key, if it said so
        /// (`m.room_key.withheld`, MSC2399).
        withheld: Option<WithheldCode>,
        session_id: Option<String>,
        raw: Raw<EncryptedEvent>,
    },
    /// Not an encrypted event, or a failure that is not about keys: the
    /// event is passed on as it came.
    Untouched,
}

/// Decrypt one event without modifying it.
pub(crate) async fn decrypt(
    ctx: &Arc<AccountContext>,
    room_id: &RoomId,
    event: &Value,
) -> Decryption {
    if event.get("type").and_then(|v| v.as_str()) != Some("m.room.encrypted") {
        return Decryption::Untouched;
    }
    let raw: Raw<EncryptedEvent> = match serde_json::from_value(event.clone()) {
        Ok(raw) => raw,
        Err(e) => {
            tracing::warn!(error = ?e, "malformed m.room.encrypted event");
            return Decryption::Untouched;
        }
    };

    match ctx
        .olm
        .try_decrypt_room_event(&raw, room_id, &machine::decryption_settings())
        .await
    {
        Ok(RoomEventDecryptionResult::Decrypted(decrypted)) => {
            let mut new_event: Value = match serde_json::from_str(decrypted.event.json().get()) {
                Ok(v) => v,
                Err(e) => {
                    tracing::error!(error = ?e, "decrypted event is not valid JSON");
                    return Decryption::Untouched;
                }
            };

            // Merge the envelope's unsigned back in (transaction_id is what
            // lets nnmatrix resolve its local echo; age/relations matter too).
            // Keys already present on the decrypted event win: they may
            // contain decrypted bundled relations.
            let original_unsigned = event.get("unsigned").and_then(Value::as_object).cloned();
            let Some(new_object) = new_event.as_object_mut() else {
                tracing::error!("decrypted event is not a JSON object");
                return Decryption::Untouched;
            };
            confine_to_envelope(event, new_object);
            let new_unsigned = new_object.entry("unsigned").or_insert_with(|| json!({}));
            if let Some(new_unsigned) = new_unsigned.as_object_mut() {
                for (key, value) in original_unsigned.unwrap_or_default() {
                    new_unsigned.entry(key).or_insert(value);
                }
                new_unsigned.insert(
                    "io.github.bhwdev.nnmatrix.e2ee".to_owned(),
                    json!({
                        "decrypted": true,
                        "encryption_info": serde_json::to_value(&*decrypted.encryption_info)
                            .unwrap_or(Value::Null),
                    }),
                );
            }

            let decrypted_type = new_event["type"].as_str().unwrap_or_default();
            if forgeable_type(decrypted_type) {
                tracing::warn!(
                    %room_id,
                    sender = %new_event["sender"],
                    event_type = decrypted_type,
                    "ignored an encrypted event of a type only the homeserver may send"
                );
                let ignored = ignored_placeholder(&new_event, decrypted_type);
                return Decryption::Decrypted(ignored);
            }

            maybe_feed_verification(ctx, &new_event).await;
            // Harvest attachment keys and expose plain URLs for nnmatrix.
            crate::crypto::media::harvest_and_rewrite_decrypted(ctx, &mut new_event).await;
            Decryption::Decrypted(new_event)
        }
        Ok(RoomEventDecryptionResult::UnableToDecrypt(info)) => Decryption::Undecryptable {
            reason: format!("{:?}", info.reason),
            withheld: match info.reason {
                UnableToDecryptReason::MissingMegolmSession { withheld_code } => withheld_code,
                _ => None,
            },
            session_id: info.session_id,
            raw,
        },
        Err(e) => {
            tracing::error!(error = ?e, "decryption failed with store error");
            Decryption::Untouched
        }
    }
}

/// Keep of a decrypted payload its type and content only. Anything else
/// its sender put next to them (a `state_key`, `redacts`, `prev_content`)
/// would pass for the homeserver's word, and nnmatrix acts on such fields.
/// Sender, event ID and timestamp are the envelope's already (matrix-sdk-
/// crypto copied them over), as is the room, which it checked. So is the
/// relation, here: the homeserver aggregates by the one in the clear, and
/// so does Element; one inside could, say, make a message an edit of
/// someone else's for nnmatrix alone.
fn confine_to_envelope(envelope: &Value, decrypted: &mut serde_json::Map<String, Value>) {
    decrypted.retain(|key, _| {
        matches!(
            key.as_str(),
            "type"
                | "content"
                | "sender"
                | "event_id"
                | "origin_server_ts"
                | "room_id"
                | "unsigned"
        )
    });
    if let Some(content) = decrypted.get_mut("content").and_then(Value::as_object_mut) {
        match envelope.pointer("/content/m.relates_to") {
            Some(relation) => {
                content.insert("m.relates_to".to_owned(), relation.clone());
            }
            None => {
                content.remove("m.relates_to");
            }
        }
    }
}

/// Is this an event type only the homeserver may deliver (state,
/// redactions, receipts, typing, account data)? Never encrypted by honest
/// clients; encrypted, any member of the room could forge it, and nnmatrix
/// acts on these wherever they appear: it would rename the room, change
/// who is a member and what they are called, or hide others' messages.
fn forgeable_type(event_type: &str) -> bool {
    (event_type.starts_with("m.room.") && event_type != "m.room.message")
        || event_type.starts_with("m.space.")
        || event_type.starts_with("org.matrix.msc3015.")
        || matches!(
            event_type,
            "m.typing"
                | "m.receipt"
                | "m.read"
                | "m.fully_read"
                | "m.presence"
                | "m.tag"
                | "m.direct"
                | "m.ignored_user_list"
                | "m.push_rules"
        )
}

/// What the client gets for a decrypted event of a forgeable type: a notice
/// saying so, in its place.
fn ignored_placeholder(decrypted: &Value, event_type: &str) -> Value {
    let mut placeholder = json!({
        "type": "m.room.message",
        "content": {
            "msgtype": "m.notice",
            "body": format!(
                "🔒 [ignored: an encrypted {event_type} event, which only the homeserver may send]"
            ),
        },
    });
    for key in [
        "event_id",
        "sender",
        "origin_server_ts",
        "room_id",
        "unsigned",
    ] {
        if let Some(value) = decrypted.get(key) {
            placeholder[key] = value.clone();
        }
    }
    if let Some(marker) = placeholder
        .pointer_mut("/unsigned/io.github.bhwdev.nnmatrix.e2ee")
        .and_then(Value::as_object_mut)
    {
        marker.insert("ignored_type".to_owned(), event_type.into());
    }
    placeholder
}

async fn decrypt_event(
    ctx: &Arc<AccountContext>,
    room_id: &RoomId,
    event: &mut Value,
    placeholder: Placeholder,
) {
    match decrypt(ctx, room_id, event).await {
        Decryption::Decrypted(new_event) => *event = new_event,
        Decryption::Undecryptable {
            reason,
            withheld,
            session_id,
            raw,
        } => {
            let session_id = session_id.as_deref();
            tracing::debug!(%room_id, ?session_id, %reason, "unable to decrypt");
            // Even a key its sender withheld may be with another of the
            // user's devices.
            maybe_request_room_key(ctx, room_id, &raw, session_id).await;
            let repairable = placeholder == Placeholder::Repairable;
            if repairable {
                ctx.repairs.track(room_id, event, session_id);
            }
            *event = utd_placeholder(event, &reason, withheld.as_ref(), session_id, repairable);
        }
        Decryption::Untouched => strip_marker(event),
    }
}

/// Remove `unsigned.io.github.bhwdev.nnmatrix.e2ee` from an event the proxy passes on as it
/// came. The marker tells nnmatrix-e2ee.el that an event reached nnmatrix
/// encrypted (it holds an encrypted message's edits to being encrypted
/// too); `unsigned` is the homeserver's to write, so one it put there
/// would pass a plaintext edit off as encrypted.
fn strip_marker(event: &mut Value) {
    if let Some(unsigned) = event.get_mut("unsigned").and_then(Value::as_object_mut) {
        unsigned.remove("io.github.bhwdev.nnmatrix.e2ee");
    }
}

/// Feed decrypted in-room verification events to the verification machine so
/// `ctl verify` also works for in-room (other-user DM) flows.
async fn maybe_feed_verification(ctx: &Arc<AccountContext>, event: &Value) {
    let event_type = event
        .get("type")
        .and_then(|v| v.as_str())
        .unwrap_or_default();
    let is_verification = event_type.starts_with("m.key.verification.")
        || (event_type == "m.room.message"
            && event.pointer("/content/msgtype").and_then(|v| v.as_str())
                == Some("m.key.verification.request"));
    if !is_verification {
        return;
    }
    match serde_json::from_value::<ruma::events::AnyMessageLikeEvent>(event.clone()) {
        Ok(parsed) => {
            if let Err(e) = ctx.olm.receive_verification_event(&parsed).await {
                tracing::warn!(error = ?e, "receive_verification_event failed");
            }
        }
        Err(e) => tracing::debug!(error = ?e, "unparsable in-room verification event"),
    }
}

/// Why a sender's client withheld a room key, in a few words.
pub(crate) fn withheld_reason(code: &WithheldCode) -> String {
    match code {
        WithheldCode::Unverified => "the sender's client shares keys only with verified devices, \
                                     and this one is not verified (nnmatrix-e2ee-bootstrap \
                                     verifies it)"
            .to_owned(),
        WithheldCode::Blacklisted => "the sender has blocked this device".to_owned(),
        WithheldCode::Unauthorised => "this device was not entitled to the key (for instance, \
                                       it was not in the room then)"
            .to_owned(),
        WithheldCode::Unavailable => {
            "your other device that was asked for the key does not have it".to_owned()
        }
        WithheldCode::NoOlm => "the sender's client could not set up an encrypted channel to \
                                this device"
            .to_owned(),
        WithheldCode::HistoryNotShared => {
            "the sender did not share this part of the room's history".to_owned()
        }
        other => format!("the sender's client withheld the key ({})", other.as_ref()),
    }
}

/// Has the sender said, with this code, that the key will not come? Then
/// no placeholder promises it; it is repaired all the same should the key
/// turn up after all (another of the user's devices, the key backup).
fn withheld_for_good(code: &WithheldCode) -> bool {
    matches!(
        code,
        WithheldCode::Blacklisted | WithheldCode::Unauthorised | WithheldCode::HistoryNotShared
    )
}

/// Replace an undecryptable event with a readable m.room.message so nnmatrix
/// (which drops m.room.encrypted silently) shows *something*.
fn utd_placeholder(
    original: &Value,
    reason: &str,
    withheld: Option<&WithheldCode>,
    session_id: Option<&str>,
    repairable: bool,
) -> Value {
    let hint = if repairable && !withheld.is_some_and(withheld_for_good) {
        " This message will update in place if its key arrives."
    } else {
        ""
    };
    let what = match withheld {
        Some(code) => format!("key withheld: {}", withheld_reason(code)),
        None => reason.to_owned(),
    };
    let mut placeholder = json!({
        "type": "m.room.message",
        "content": {
            "msgtype": "m.text",
            "body": format!("🔒 [undecryptable: {what}]{hint}"),
        },
    });
    for key in ["event_id", "sender", "origin_server_ts", "room_id"] {
        if let Some(v) = original.get(key) {
            placeholder[key] = v.clone();
        }
    }
    let mut unsigned = original
        .get("unsigned")
        .and_then(Value::as_object)
        .cloned()
        .unwrap_or_default();
    let mut marker = json!({ "utd": true, "session_id": session_id });
    if let Some(code) = withheld {
        marker["withheld_code"] = code.as_ref().into();
    }
    unsigned.insert("io.github.bhwdev.nnmatrix.e2ee".to_owned(), marker);
    placeholder["unsigned"] = Value::Object(unsigned);
    placeholder
}

/// Ask other own-devices / original sender for the missing room key, once per
/// megolm session.
async fn maybe_request_room_key(
    ctx: &Arc<AccountContext>,
    room_id: &RoomId,
    raw: &Raw<EncryptedEvent>,
    session_id: Option<&str>,
) {
    let Some(session_id) = session_id else { return };
    {
        let mut requested = ctx.rooms.requested_sessions.lock().await;
        if !requested.insert(session_id.to_owned()) {
            return;
        }
    }

    let ctx = ctx.clone();
    let room_id = room_id.to_owned();
    let raw = raw.clone();
    let session_id = session_id.to_owned();
    tokio::spawn(async move {
        let result = async {
            // The request sits in the machine's outgoing queue until marked
            // as sent; without the pump lock a concurrent pump sends it too.
            let _guard = ctx.pump_lock.lock().await;
            let (cancellation, request) = ctx.olm.request_room_key(&raw, &room_id).await?;
            if let Some(cancellation) = cancellation {
                machine::send_and_mark(&ctx, &cancellation).await?;
            }
            machine::send_and_mark(&ctx, &request).await?;
            anyhow::Ok(())
        }
        .await;
        match result {
            Ok(()) => tracing::info!(%room_id, %session_id, "room key requested"),
            Err(e) => {
                tracing::warn!(%room_id, %session_id, error = ?e, "room key request failed");
                // Allow a retry on a later UTD for this session.
                ctx.rooms
                    .requested_sessions
                    .lock()
                    .await
                    .remove(&session_id);
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decrypted_payloads_keep_only_type_and_content() {
        let envelope = json!({
            "type": "m.room.encrypted",
            "event_id": "$abc",
            "sender": "@mallory:example.org",
            "content": { "algorithm": "m.megolm.v1.aes-sha2", "ciphertext": "..." },
        });
        // What matrix-sdk-crypto makes of a payload Mallory wrote.
        let mut decrypted = json!({
            "type": "m.room.message",
            "content": {
                "msgtype": "m.text",
                "body": "hi",
                "m.relates_to": { "rel_type": "m.replace", "event_id": "$alices" },
            },
            "state_key": "@alice:example.org",
            "redacts": "$alices",
            "prev_content": { "membership": "join" },
            "room_id": "!room:example.org",
            "sender": "@mallory:example.org",
            "event_id": "$abc",
            "origin_server_ts": 1,
            "unsigned": { "age": 5 },
        });
        confine_to_envelope(&envelope, decrypted.as_object_mut().unwrap());
        let keys: std::collections::BTreeSet<&str> = decrypted
            .as_object()
            .unwrap()
            .keys()
            .map(String::as_str)
            .collect();
        assert_eq!(
            keys,
            [
                "content",
                "event_id",
                "origin_server_ts",
                "room_id",
                "sender",
                "type",
                "unsigned"
            ]
            .into()
        );
        // No relation in the clear: none at all.
        assert_eq!(
            decrypted["content"],
            json!({ "msgtype": "m.text", "body": "hi" })
        );

        // The relation in the clear is the one that counts.
        let clear = json!({ "rel_type": "m.annotation", "event_id": "$x", "key": "👍" });
        let envelope = json!({ "content": { "m.relates_to": clear } });
        let mut decrypted = json!({
            "type": "m.reaction",
            "content": { "m.relates_to": { "rel_type": "m.replace", "event_id": "$y" } },
        });
        confine_to_envelope(&envelope, decrypted.as_object_mut().unwrap());
        assert_eq!(decrypted["content"]["m.relates_to"], clear);
    }

    #[test]
    fn markers_on_events_passed_on_untouched_are_removed() {
        let mut event = json!({
            "type": "m.room.message",
            "content": { "body": "* forged", "m.new_content": { "body": "forged" } },
            "unsigned": { "age": 1, "io.github.bhwdev.nnmatrix.e2ee": { "decrypted": true } },
        });
        strip_marker(&mut event);
        assert_eq!(event["unsigned"], json!({ "age": 1 }));
        // Nothing to remove, nothing changes.
        let mut plain = json!({ "type": "m.room.message", "content": {} });
        strip_marker(&mut plain);
        assert_eq!(plain, json!({ "type": "m.room.message", "content": {} }));
    }

    #[test]
    fn homeserver_only_types_are_forgeable() {
        for event_type in [
            "m.room.member",
            "m.room.name",
            "m.room.topic",
            "m.room.avatar",
            "m.room.power_levels",
            "m.room.redaction",
            "m.room.tombstone",
            "m.room.canonical_alias",
            "m.room.encryption",
            "m.room.encrypted",
            "m.room.create",
            "m.space.child",
            "m.typing",
            "m.receipt",
            "m.read",
            "m.fully_read",
            "org.matrix.msc3015.m.room.name.override",
        ] {
            assert!(forgeable_type(event_type), "{event_type}");
        }
        for event_type in [
            "m.room.message",
            "m.reaction",
            "m.sticker",
            "m.call.invite",
            "m.poll.start",
            "m.key.verification.start",
            "org.example.custom",
            "",
        ] {
            assert!(!forgeable_type(event_type), "{event_type}");
        }
    }

    #[test]
    fn ignored_events_say_what_they_were() {
        let decrypted = json!({
            "type": "m.room.name",
            "event_id": "$abc",
            "sender": "@mallory:example.org",
            "origin_server_ts": 7,
            "content": { "name": "Pwned" },
            "unsigned": { "transaction_id": "t1", "io.github.bhwdev.nnmatrix.e2ee": { "decrypted": true } },
        });
        let placeholder = ignored_placeholder(&decrypted, "m.room.name");
        assert_eq!(placeholder["type"], "m.room.message");
        assert_eq!(placeholder["content"]["msgtype"], "m.notice");
        assert!(
            placeholder["content"]["body"]
                .as_str()
                .unwrap()
                .contains("m.room.name")
        );
        assert!(!placeholder.to_string().contains("Pwned"));
        assert_eq!(placeholder["event_id"], "$abc");
        assert_eq!(placeholder["sender"], "@mallory:example.org");
        assert_eq!(placeholder["unsigned"]["transaction_id"], "t1");
        assert_eq!(
            placeholder["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["ignored_type"],
            "m.room.name"
        );
    }

    #[test]
    fn utd_placeholder_preserves_envelope() {
        let original = json!({
            "type": "m.room.encrypted",
            "event_id": "$abc",
            "sender": "@alice:example.org",
            "origin_server_ts": 1234,
            "content": {"algorithm": "m.megolm.v1.aes-sha2", "ciphertext": "..."},
            "unsigned": {"transaction_id": "1-999", "age": 5},
        });
        let placeholder = utd_placeholder(&original, "MissingRoomKey", None, Some("sess"), true);
        assert_eq!(placeholder["type"], "m.room.message");
        assert_eq!(placeholder["event_id"], "$abc");
        assert_eq!(placeholder["sender"], "@alice:example.org");
        assert_eq!(placeholder["origin_server_ts"], 1234);
        // nnmatrix's local-echo resolution needs transaction_id to survive.
        assert_eq!(placeholder["unsigned"]["transaction_id"], "1-999");
        assert_eq!(
            placeholder["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["utd"],
            true
        );
        assert!(
            placeholder["content"]["body"]
                .as_str()
                .unwrap()
                .contains("MissingRoomKey")
        );
    }

    #[test]
    fn utd_placeholder_copes_with_sparse_events() {
        // No unsigned, no session ID (e.g. a malformed event).
        let original = json!({ "type": "m.room.encrypted", "event_id": "$abc" });
        let placeholder = utd_placeholder(&original, "MalformedEncryptedEvent", None, None, false);
        assert_eq!(placeholder["event_id"], "$abc");
        assert_eq!(placeholder["content"]["msgtype"], "m.text");
        assert_eq!(
            placeholder["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["utd"],
            true
        );
        assert!(placeholder["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["session_id"].is_null());
        // Absent envelope fields are not invented.
        assert!(placeholder.get("sender").is_none());
        assert!(placeholder.get("origin_server_ts").is_none());
        // The ciphertext is dropped, not carried along.
        assert!(!placeholder.to_string().contains("ciphertext"));
    }

    #[test]
    fn utd_placeholder_keeps_room_id_for_history_endpoints() {
        let original = json!({
            "type": "m.room.encrypted",
            "event_id": "$abc",
            "room_id": "!room:example.org",
            "content": { "ciphertext": "..." },
        });
        let placeholder = utd_placeholder(&original, "MissingRoomKey", None, Some("sess"), false);
        assert_eq!(placeholder["room_id"], "!room:example.org");
        assert_eq!(
            placeholder["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["session_id"],
            "sess"
        );
    }

    #[test]
    fn utd_placeholder_only_promises_what_will_happen() {
        let original = json!({ "type": "m.room.encrypted", "event_id": "$abc" });
        let body = |repairable| {
            utd_placeholder(&original, "MissingRoomKey", None, None, repairable)["content"]["body"]
                .as_str()
                .unwrap()
                .to_owned()
        };
        assert!(body(true).contains("update in place"));
        // Notifications are never repaired: no such promise there.
        assert_eq!(body(false), "🔒 [undecryptable: MissingRoomKey]");
    }

    #[test]
    fn utd_placeholder_says_why_a_key_was_withheld() {
        let original = json!({ "type": "m.room.encrypted", "event_id": "$abc" });
        let placeholder = |code: &str| {
            let code = WithheldCode::from(code);
            utd_placeholder(
                &original,
                "MissingMegolmSession",
                Some(&code),
                Some("s"),
                true,
            )
        };
        let body = |code: &str| {
            placeholder(code)["content"]["body"]
                .as_str()
                .unwrap()
                .to_owned()
        };

        // In words, not as the SDK's Debug output.
        let unverified = body("m.unverified");
        assert!(
            unverified.starts_with("🔒 [undecryptable: key withheld: "),
            "{unverified}"
        );
        assert!(unverified.contains("not verified"), "{unverified}");
        assert!(
            unverified.contains("nnmatrix-e2ee-bootstrap"),
            "{unverified}"
        );
        assert!(!unverified.contains("MissingMegolmSession"), "{unverified}");
        assert_eq!(
            placeholder("m.unverified")["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["withheld_code"],
            "m.unverified"
        );

        // Verified, this device may still get the key from another one of
        // the user's, or from the backup ...
        assert!(unverified.contains("update in place"));
        assert!(body("m.no_olm").contains("update in place"));
        // ... but a sender who said no promises nothing.
        for code in ["m.blacklisted", "m.unauthorised", "m.history_not_shared"] {
            assert!(!body(code).contains("update in place"), "{code}");
        }
        assert!(body("m.blacklisted").contains("blocked this device"));
        // Codes from elsewhere are named.
        assert!(body("org.example.reason").contains("(org.example.reason)"));
    }
}
