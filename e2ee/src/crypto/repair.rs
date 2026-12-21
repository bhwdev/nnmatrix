//! Late-key repair. The proxy is a pass-through: once nnmatrix has rendered an
//! "undecryptable" placeholder, a key that arrives later cannot rewrite it.
//! So remember the events that were delivered as placeholders and, when
//! their room key turns up, hand nnmatrix a synthetic `m.replace` edit through
//! its next /sync: nnmatrix swaps the placeholder for the real content in place.

use std::collections::{HashMap, HashSet, VecDeque};
use std::sync::{Arc, Mutex};

use ruma::{OwnedRoomId, RoomId};
use serde_json::{Value, json};

use crate::crypto::decrypt::{self, Decryption};
use crate::session::AccountContext;

/// How many placeholders to remember per account. Beyond this the oldest
/// are forgotten; they still decrypt when the room's history is refetched.
const MAX_PENDING: usize = 2000;

/// An event the client was shown as a placeholder.
#[derive(Clone)]
pub struct PendingRepair {
    pub room_id: OwnedRoomId,
    pub event_id: String,
    pub session_id: Option<String>,
    /// The original m.room.encrypted event, as the homeserver sent it.
    pub event: Value,
}

#[derive(Default)]
struct Inner {
    pending: HashMap<String, PendingRepair>,
    /// Event IDs in arrival order, for bounding `pending`.
    order: VecDeque<String>,
    /// Megolm sessions whose key arrived since the last client sync.
    ready_sessions: HashSet<String>,
    /// Keys were imported in bulk (key file, backup): retry everything.
    retry_all: bool,
}

impl Inner {
    fn is_ready(&self, repair: &PendingRepair) -> bool {
        self.retry_all
            || repair
                .session_id
                .as_ref()
                .is_some_and(|id| self.ready_sessions.contains(id))
    }

    fn any_ready(&self) -> bool {
        self.pending.values().any(|repair| self.is_ready(repair))
    }
}

/// Per-account queue of placeholders awaiting their keys.
#[derive(Default)]
pub struct RepairQueue {
    inner: Mutex<Inner>,
    /// Signalled when a repair becomes possible, so a client /sync that is
    /// long-polling upstream can be answered right away.
    wake: tokio::sync::Notify,
}

impl RepairQueue {
    /// Remember an event that is being delivered as a placeholder.
    pub fn track(&self, room_id: &RoomId, event: &Value, session_id: Option<&str>) {
        let Some(event_id) = event.get("event_id").and_then(Value::as_str) else {
            return;
        };
        let mut inner = self.inner.lock().unwrap();
        if inner.pending.contains_key(event_id) {
            return;
        }
        inner.pending.insert(
            event_id.to_owned(),
            PendingRepair {
                room_id: room_id.to_owned(),
                event_id: event_id.to_owned(),
                session_id: session_id.map(ToOwned::to_owned),
                event: event.clone(),
            },
        );
        inner.order.push_back(event_id.to_owned());
        while inner.order.len() > MAX_PENDING {
            if let Some(oldest) = inner.order.pop_front() {
                inner.pending.remove(&oldest);
            }
        }
    }

    /// Room keys for these megolm sessions have just arrived.
    pub fn note_room_keys(&self, session_ids: impl IntoIterator<Item = String>) {
        let mut inner = self.inner.lock().unwrap();
        if inner.pending.is_empty() {
            return;
        }
        inner.ready_sessions.extend(session_ids);
        if inner.any_ready() {
            self.wake.notify_waiters();
        } else {
            // Keys nobody is waiting for: nothing to remember.
            inner.ready_sessions.clear();
        }
    }

    /// Many keys arrived at once (key import, backup restore).
    pub fn note_bulk_import(&self) {
        let mut inner = self.inner.lock().unwrap();
        if inner.pending.is_empty() {
            return;
        }
        inner.retry_all = true;
        self.wake.notify_waiters();
    }

    pub fn has_ready(&self) -> bool {
        self.inner.lock().unwrap().any_ready()
    }

    /// Resolves the next time a repair becomes possible.
    pub fn woken(&self) -> tokio::sync::futures::Notified<'_> {
        self.wake.notified()
    }

    /// Remove and return the placeholders whose keys should now be there.
    fn take_ready(&self) -> Vec<PendingRepair> {
        let mut inner = self.inner.lock().unwrap();
        let ready: Vec<String> = inner
            .pending
            .values()
            .filter(|repair| inner.is_ready(repair))
            .map(|repair| repair.event_id.clone())
            .collect();
        inner.ready_sessions.clear();
        inner.retry_all = false;
        // Oldest first, so repairs land in the timeline in a stable order.
        let mut taken = Vec::with_capacity(ready.len());
        let ready: HashSet<String> = ready.into_iter().collect();
        let mut order = std::mem::take(&mut inner.order);
        order.retain(|event_id| {
            if !ready.contains(event_id) {
                return true;
            }
            if let Some(repair) = inner.pending.remove(event_id) {
                taken.push(repair);
            }
            false
        });
        inner.order = order;
        taken
    }

    /// Put back a placeholder whose key turned out not to be there after all.
    fn requeue(&self, repair: PendingRepair) {
        let mut inner = self.inner.lock().unwrap();
        inner.order.push_back(repair.event_id.clone());
        inner.pending.insert(repair.event_id.clone(), repair);
    }

    /// Snapshot of what is waiting, for `ctl debug`.
    pub fn pending(&self) -> Vec<PendingRepair> {
        let inner = self.inner.lock().unwrap();
        inner
            .order
            .iter()
            .filter_map(|event_id| inner.pending.get(event_id).cloned())
            .collect()
    }
}

/// The shape of the sync response repairs go into.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Shape {
    /// /v3/sync: `rooms.join.ROOM.timeline.events`.
    V3,
    /// Sliding sync: `rooms.ROOM.timeline`.
    Sliding,
}

/// Key of the flag the proxy puts on a sliding sync room entry it made up
/// to carry repairs, with nothing from the homeserver in it.
pub const SYNTHETIC_ROOM: &str = "io.github.bhwdev.nnmatrix.e2ee.synthetic";

/// Decrypt the placeholders whose keys have arrived and append the
/// replacing edits to the client's /sync response.
pub async fn inject(ctx: &Arc<AccountContext>, body: &mut Value) -> usize {
    inject_shaped(ctx, body, Shape::V3).await
}

/// `inject`, for a sliding sync response.
pub async fn inject_sliding(ctx: &Arc<AccountContext>, body: &mut Value) -> usize {
    inject_shaped(ctx, body, Shape::Sliding).await
}

async fn inject_shaped(ctx: &Arc<AccountContext>, body: &mut Value, shape: Shape) -> usize {
    let ready = ctx.repairs.take_ready();
    if ready.is_empty() {
        return 0;
    }
    // Events this very response delivers (now decrypted) need no repair.
    let delivered = delivered_event_ids(body, shape);

    let mut repaired = 0;
    for repair in ready {
        if delivered.contains(&repair.event_id) {
            continue;
        }
        let Decryption::Decrypted(plain) =
            decrypt::decrypt(ctx, &repair.room_id, &repair.event).await
        else {
            ctx.repairs.requeue(repair);
            continue;
        };
        let Some(edit) = synthetic_edit(&plain) else {
            continue;
        };
        let last_unread = ctx.rooms.last_unread_notifications(&repair.room_id);
        let pushed = match shape {
            Shape::V3 => push_into_sync(body, &repair.room_id, edit, last_unread),
            // Absent fields of a sliding sync room entry mean "unchanged":
            // no counts to repeat.
            Shape::Sliding => {
                last_unread.is_some() && push_into_sliding_sync(body, &repair.room_id, edit)
            }
        };
        if pushed {
            repaired += 1;
            tracing::info!(room_id = %repair.room_id, event_id = %repair.event_id, "repaired placeholder with late key");
        }
    }
    repaired
}

/// The events this response delivers decrypted. One it delivers as a
/// placeholder again (nnmatrix synced from scratch, say) still needs its
/// repair.
fn delivered_event_ids(body: &Value, shape: Shape) -> HashSet<String> {
    let (rooms, timeline) = match shape {
        Shape::V3 => ("/rooms/join", "/timeline/events"),
        Shape::Sliding => ("/rooms", "/timeline"),
    };
    body.pointer(rooms)
        .and_then(Value::as_object)
        .into_iter()
        .flat_map(|rooms| rooms.values())
        .filter_map(|room| room.pointer(timeline)?.as_array())
        .flatten()
        .filter(|event| {
            event.pointer("/unsigned/io.github.bhwdev.nnmatrix.e2ee/utd")
                != Some(&Value::Bool(true))
        })
        .filter_map(|event| event.get("event_id")?.as_str())
        .map(ToOwned::to_owned)
        .collect()
}

/// Append an event to a joined room's timeline in a /sync body. Returns
/// false if the client is no longer in the room (`last_unread` is None:
/// see `RoomTracker::last_unread_notifications`), or if the body has no
/// place for it: the homeserver's answer has another shape than a sync's.
fn push_into_sync(
    body: &mut Value,
    room_id: &RoomId,
    event: Value,
    last_unread: Option<Option<Value>>,
) -> bool {
    /// The object under `key`, made if absent; None if something else is
    /// there.
    fn object<'a>(
        map: &'a mut serde_json::Map<String, Value>,
        key: &str,
    ) -> Option<&'a mut serde_json::Map<String, Value>> {
        let value = map.entry(key).or_insert(Value::Null);
        if value.is_null() {
            *value = json!({});
        }
        value.as_object_mut()
    }

    let Some(join) = body
        .as_object_mut()
        .and_then(|body| object(body, "rooms"))
        .and_then(|rooms| object(rooms, "join"))
    else {
        return false;
    };
    if !join.contains_key(room_id.as_str()) {
        // The homeserver had nothing to say about this room. nnmatrix replaces
        // a room's unread counts with whatever each room entry carries, so
        // an entry of our own must repeat the last ones it was given.
        let Some(unread) = last_unread else {
            return false;
        };
        let mut entry = json!({ "timeline": { "events": [], "limited": false } });
        if let Some(unread) = unread {
            entry["unread_notifications"] = unread;
        }
        join.insert(room_id.as_str().to_owned(), entry);
    }
    let Some(timeline) = join
        .get_mut(room_id.as_str())
        .and_then(Value::as_object_mut)
        .and_then(|room| object(room, "timeline"))
    else {
        return false;
    };
    let events = timeline.entry("events").or_insert(Value::Null);
    if !events.is_array() {
        *events = json!([]);
    }
    if let Some(events) = events.as_array_mut() {
        events.push(event);
    }
    true
}

/// Append an event to a room's timeline in a sliding sync body, making a
/// room entry (flagged `SYNTHETIC_ROOM`) if the response has none.
fn push_into_sliding_sync(body: &mut Value, room_id: &RoomId, event: Value) -> bool {
    let Some(body) = body.as_object_mut() else {
        return false;
    };
    let rooms = body.entry("rooms").or_insert_with(|| json!({}));
    let Some(rooms) = rooms.as_object_mut() else {
        return false;
    };
    let room = rooms
        .entry(room_id.as_str())
        .or_insert_with(|| json!({ SYNTHETIC_ROOM: true }));
    let Some(room) = room.as_object_mut() else {
        return false;
    };
    let timeline = room.entry("timeline").or_insert_with(|| json!([]));
    match timeline.as_array_mut() {
        Some(events) => {
            events.push(event);
            true
        }
        None => false,
    }
}

/// Build the event that makes the client replace a placeholder with the
/// decrypted event `plain`. The placeholder was an m.room.message carrying
/// the original event ID, so this is an `m.replace` edit of that ID with the
/// same sender and timestamp.
pub fn synthetic_edit(plain: &Value) -> Option<Value> {
    let event_id = plain.get("event_id")?.as_str()?;
    let event_type = plain.get("type")?.as_str()?;

    let mut new_content = match event_type {
        "m.room.message" => {
            let content = plain.get("content")?;
            // An edit of some other message: show what it changed the text to.
            let is_edit = content
                .pointer("/m.relates_to/rel_type")
                .and_then(Value::as_str)
                == Some("m.replace");
            match content.get("m.new_content") {
                Some(inner) if is_edit => inner.clone(),
                _ => content.clone(),
            }
        }
        // An edit cannot change an event's type; say what it was instead.
        "m.reaction" => {
            let key = plain
                .pointer("/content/m.relates_to/key")
                .and_then(Value::as_str)
                .unwrap_or("?");
            json!({ "msgtype": "m.notice", "body": format!("🔓 reacted with {key}") })
        }
        other => json!({
            "msgtype": "m.notice",
            "body": format!("🔓 [{other}, which cannot be shown here]"),
        }),
    };
    let new_content_object = new_content.as_object_mut()?;
    // A reply stays a reply; any other relation belongs to the original.
    let reply = new_content_object
        .remove("m.relates_to")
        .and_then(|relation| relation.get("m.in_reply_to").cloned());

    // nnmatrix renders an edit from its top-level msgtype/url/info and takes
    // the body from m.new_content, so carry the content in both places.
    let mut content = new_content.clone();
    content["m.new_content"] = new_content;
    content["m.relates_to"] = json!({ "rel_type": "m.replace", "event_id": event_id });
    if let Some(reply) = reply {
        content["m.relates_to"]["m.in_reply_to"] = reply;
    }

    let mut marker = plain
        .pointer("/unsigned/io.github.bhwdev.nnmatrix.e2ee")
        .cloned()
        .unwrap_or_else(|| json!({}));
    marker["repairs"] = event_id.into();

    let mut edit = json!({
        "type": "m.room.message",
        "event_id": format!("{event_id}~decrypted"),
        "content": content,
        "unsigned": { "io.github.bhwdev.nnmatrix.e2ee": marker },
    });
    for key in ["sender", "origin_server_ts", "room_id"] {
        if let Some(value) = plain.get(key) {
            edit[key] = value.clone();
        }
    }
    Some(edit)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn repairs_go_into_sliding_sync_rooms() {
        let room = ruma::room_id!("!r:x");
        // Into the room's timeline, when the response has the room ...
        let mut body =
            json!({ "pos": "1", "rooms": { "!r:x": { "timeline": [{ "event_id": "$a" }] } } });
        assert!(push_into_sliding_sync(
            &mut body,
            room,
            json!({ "event_id": "$edit" })
        ));
        assert_eq!(body["rooms"]["!r:x"]["timeline"][1]["event_id"], "$edit");
        assert!(body["rooms"]["!r:x"].get(SYNTHETIC_ROOM).is_none());
        // ... else in an entry of its own, flagged.
        let mut body = json!({ "pos": "1" });
        assert!(push_into_sliding_sync(
            &mut body,
            room,
            json!({ "event_id": "$edit" })
        ));
        assert_eq!(body["rooms"]["!r:x"]["timeline"][0]["event_id"], "$edit");
        assert_eq!(body["rooms"]["!r:x"][SYNTHETIC_ROOM], true);
        // Delivered events are recognized in this shape too.
        let ids = delivered_event_ids(&body, Shape::Sliding);
        assert!(ids.contains("$edit"));
    }

    fn room() -> OwnedRoomId {
        "!room:example.org".parse().unwrap()
    }

    fn encrypted(event_id: &str) -> Value {
        json!({ "type": "m.room.encrypted", "event_id": event_id, "content": {} })
    }

    fn ids(repairs: &[PendingRepair]) -> Vec<&str> {
        repairs.iter().map(|r| r.event_id.as_str()).collect()
    }

    #[test]
    fn repairs_become_ready_when_their_session_key_arrives() {
        let queue = RepairQueue::default();
        queue.track(&room(), &encrypted("$a"), Some("session1"));
        queue.track(&room(), &encrypted("$b"), Some("session2"));
        queue.track(&room(), &encrypted("$c"), Some("session1"));
        assert!(!queue.has_ready());
        assert!(queue.take_ready().is_empty());

        queue.note_room_keys(["session1".to_owned()]);
        assert!(queue.has_ready());
        assert_eq!(ids(&queue.take_ready()), ["$a", "$c"]);
        // Taken once; the other session's event keeps waiting.
        assert!(!queue.has_ready());
        assert_eq!(ids(&queue.pending()), ["$b"]);
    }

    #[test]
    fn unrelated_keys_wake_nobody() {
        let queue = RepairQueue::default();
        // Nothing pending at all: the key is not even remembered, so an
        // event tracked afterwards is not considered ready by mistake.
        queue.note_room_keys(["session1".to_owned()]);
        queue.track(&room(), &encrypted("$a"), Some("session1"));
        assert!(!queue.has_ready());

        queue.note_room_keys(["other".to_owned()]);
        assert!(!queue.has_ready());
        assert_eq!(queue.pending().len(), 1);
    }

    #[test]
    fn bulk_import_retries_everything_including_sessionless_events() {
        let queue = RepairQueue::default();
        queue.track(&room(), &encrypted("$a"), Some("session1"));
        queue.track(&room(), &encrypted("$b"), None);
        queue.note_bulk_import();
        assert!(queue.has_ready());
        assert_eq!(ids(&queue.take_ready()), ["$a", "$b"]);
        // The retry is one-shot.
        queue.track(&room(), &encrypted("$c"), Some("session9"));
        assert!(!queue.has_ready());
    }

    #[test]
    fn failed_repairs_wait_for_the_next_key() {
        let queue = RepairQueue::default();
        queue.track(&room(), &encrypted("$a"), Some("session1"));
        queue.note_room_keys(["session1".to_owned()]);
        let taken = queue.take_ready();
        queue.requeue(taken.into_iter().next().unwrap());
        assert!(!queue.has_ready());
        queue.note_room_keys(["session1".to_owned()]);
        assert_eq!(ids(&queue.take_ready()), ["$a"]);
    }

    #[test]
    fn tracking_is_idempotent_and_bounded() {
        let queue = RepairQueue::default();
        queue.track(&room(), &encrypted("$a"), Some("first"));
        // Seen again (say via /messages): the first record stands.
        queue.track(&room(), &encrypted("$a"), Some("second"));
        assert_eq!(queue.pending().len(), 1);
        assert_eq!(queue.pending()[0].session_id.as_deref(), Some("first"));
        // Events without an ID cannot be targeted by an edit.
        queue.track(&room(), &json!({ "type": "m.room.encrypted" }), Some("s"));
        assert_eq!(queue.pending().len(), 1);

        for i in 0..MAX_PENDING + 5 {
            queue.track(&room(), &encrypted(&format!("$n{i}")), Some("s"));
        }
        let pending = queue.pending();
        assert_eq!(pending.len(), MAX_PENDING);
        assert_eq!(pending[0].event_id, "$n5");
    }

    fn plain_message(content: Value) -> Value {
        json!({
            "type": "m.room.message",
            "event_id": "$orig",
            "sender": "@alice:example.org",
            "origin_server_ts": 1234,
            "content": content,
            "unsigned": { "age": 5, "io.github.bhwdev.nnmatrix.e2ee": { "decrypted": true } },
        })
    }

    #[test]
    fn edit_replaces_the_placeholder_in_place() {
        let edit =
            synthetic_edit(&plain_message(json!({ "msgtype": "m.text", "body": "hi" }))).unwrap();
        assert_eq!(edit["type"], "m.room.message");
        // Its own ID, but the original's author and time: nnmatrix puts the
        // edit where the placeholder was and shows the original timestamp.
        assert_eq!(edit["event_id"], "$orig~decrypted");
        assert_eq!(edit["sender"], "@alice:example.org");
        assert_eq!(edit["origin_server_ts"], 1234);
        assert_eq!(
            edit["content"]["m.relates_to"],
            json!({ "rel_type": "m.replace", "event_id": "$orig" })
        );
        assert_eq!(
            edit["content"]["m.new_content"],
            json!({ "msgtype": "m.text", "body": "hi" })
        );
        // nnmatrix reads msgtype (and media fields) from the top level.
        assert_eq!(edit["content"]["msgtype"], "m.text");
        assert_eq!(edit["content"]["body"], "hi");
        assert_eq!(
            edit["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["decrypted"],
            true
        );
        assert_eq!(
            edit["unsigned"]["io.github.bhwdev.nnmatrix.e2ee"]["repairs"],
            "$orig"
        );
    }

    #[test]
    fn edit_keeps_media_and_reply_rendering() {
        let edit = synthetic_edit(&plain_message(json!({
            "msgtype": "m.image",
            "body": "cat.png",
            "url": "mxc://example.org/abc",
            "info": { "mimetype": "image/png" },
            "m.relates_to": { "m.in_reply_to": { "event_id": "$parent" } },
        })))
        .unwrap();
        let content = &edit["content"];
        assert_eq!(content["msgtype"], "m.image");
        assert_eq!(content["url"], "mxc://example.org/abc");
        assert_eq!(content["info"]["mimetype"], "image/png");
        assert_eq!(content["m.relates_to"]["rel_type"], "m.replace");
        assert_eq!(
            content["m.relates_to"]["m.in_reply_to"]["event_id"],
            "$parent"
        );
        // m.new_content itself carries no relation, per the spec.
        assert!(content["m.new_content"].get("m.relates_to").is_none());
        assert_eq!(content["m.new_content"]["url"], "mxc://example.org/abc");
    }

    #[test]
    fn edit_of_an_edit_shows_the_new_text() {
        let edit = synthetic_edit(&plain_message(json!({
            "msgtype": "m.text",
            "body": "* fixed",
            "m.new_content": { "msgtype": "m.text", "body": "fixed" },
            "m.relates_to": { "rel_type": "m.replace", "event_id": "$other" },
        })))
        .unwrap();
        assert_eq!(edit["content"]["m.new_content"]["body"], "fixed");
        assert_eq!(edit["content"]["body"], "fixed");
        // It replaces the placeholder, not the message the original edited.
        assert_eq!(edit["content"]["m.relates_to"]["event_id"], "$orig");
    }

    #[test]
    fn non_message_events_become_a_one_line_note() {
        let reaction = json!({
            "type": "m.reaction",
            "event_id": "$orig",
            "sender": "@alice:example.org",
            "origin_server_ts": 1,
            "content": {
                "m.relates_to": { "rel_type": "m.annotation", "event_id": "$target", "key": "👍" },
            },
        });
        let edit = synthetic_edit(&reaction).unwrap();
        assert_eq!(edit["type"], "m.room.message");
        assert_eq!(edit["content"]["msgtype"], "m.notice");
        assert_eq!(
            edit["content"]["m.new_content"]["body"],
            "🔓 reacted with 👍"
        );
        assert_eq!(edit["content"]["m.relates_to"]["event_id"], "$orig");

        let mut sticker = reaction.clone();
        sticker["type"] = "m.sticker".into();
        let edit = synthetic_edit(&sticker).unwrap();
        assert!(
            edit["content"]["body"]
                .as_str()
                .unwrap()
                .contains("[m.sticker")
        );
    }

    #[test]
    fn events_without_identity_cannot_be_repaired() {
        assert!(synthetic_edit(&json!({ "type": "m.room.message", "content": {} })).is_none());
        assert!(synthetic_edit(&json!({ "event_id": "$a", "content": {} })).is_none());
        assert!(synthetic_edit(&json!({ "type": "m.room.message", "event_id": "$a" })).is_none());
    }

    #[test]
    fn placeholders_delivered_again_still_await_their_repair() {
        let body = json!({ "rooms": { "join": { "!a:hs": { "timeline": { "events": [
            { "event_id": "$plain", "unsigned": { "io.github.bhwdev.nnmatrix.e2ee": { "decrypted": true } } },
            { "event_id": "$utd", "unsigned": { "io.github.bhwdev.nnmatrix.e2ee": { "utd": true } } },
        ] } } } } });
        let ids = delivered_event_ids(&body, Shape::V3);
        assert!(ids.contains("$plain"));
        assert!(!ids.contains("$utd"));
    }

    #[test]
    fn edits_go_wherever_a_sync_body_has_room_for_them() {
        let room = room();
        let r = room.as_str();
        let edit = json!({ "event_id": "$edit" });
        let timeline = |body: &Value| body["rooms"]["join"][r]["timeline"]["events"].clone();

        // The room's own entry, whatever the homeserver left out of it.
        for mut body in [
            json!({ "rooms": { "join": { r: { "timeline": { "events": [{ "event_id": "$1" }] } } } } }),
            json!({ "rooms": { "join": { r: { "timeline": { "events": null } } } } }),
            json!({ "rooms": { "join": { r: { "timeline": null } } } }),
            json!({ "rooms": { "join": { r: {} } } }),
        ] {
            assert!(
                push_into_sync(&mut body, &room, edit.clone(), None),
                "{body}"
            );
            assert_eq!(timeline(&body).as_array().unwrap().last(), Some(&edit));
        }
        // An entry of its own, for a room the client is in.
        for body in [
            json!({ "next_batch": "s1" }),
            json!({ "rooms": null }),
            json!({ "rooms": { "join": null } }),
        ] {
            assert!(!push_into_sync(
                &mut body.clone(),
                &room,
                edit.clone(),
                None
            ));
            let mut body = body;
            let unread = Some(Some(json!({ "highlight_count": 1 })));
            assert!(push_into_sync(&mut body, &room, edit.clone(), unread));
            assert_eq!(timeline(&body), json!([edit]));
            assert_eq!(
                body["rooms"]["join"][r]["unread_notifications"]["highlight_count"],
                1
            );
        }
        // A body of another shape is left as it is, not a reason to panic.
        for body in [
            json!([]),
            json!({ "rooms": [] }),
            json!({ "rooms": { "join": 5 } }),
            json!({ "rooms": { "join": { r: 5 } } }),
            json!({ "rooms": { "join": { r: { "timeline": "x" } } } }),
        ] {
            let mut pushed = body.clone();
            assert!(
                !push_into_sync(&mut pushed, &room, edit.clone(), Some(None)),
                "{body}"
            );
            assert_eq!(pushed, body);
        }
    }

    #[test]
    fn delivered_ids_cover_all_joined_rooms() {
        let body = json!({
            "rooms": { "join": {
                "!a:hs": { "timeline": { "events": [{ "event_id": "$1" }, { "event_id": "$2" }] } },
                "!b:hs": { "timeline": { "events": [{ "event_id": "$3" }, {}] } },
                "!c:hs": {},
            } },
        });
        let ids = delivered_event_ids(&body, Shape::V3);
        assert_eq!(ids.len(), 3);
        assert!(ids.contains("$3"));
        assert!(delivered_event_ids(&json!({ "next_batch": "s1" }), Shape::V3).is_empty());
    }
}
