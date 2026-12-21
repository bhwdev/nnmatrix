//! Unread and highlight counts for encrypted rooms.
//!
//! A homeserver counts the notifications of a room by evaluating the user's
//! push rules on its events, which it cannot do on encrypted ones: it sees
//! an `m.room.encrypted` event, which the default rules count as a
//! notification, but never as a highlight (a mention, a keyword).  The
//! proxy, which decrypts them, evaluates the rules on the decrypted events,
//! keeps per room which of them since the user's last read receipt notify
//! and highlight, and corrects the counts the client gets: at least as many
//! highlights (and notifications) as it found.  What it found is a lower
//! bound: only events it decrypted since it started, from the last receipt
//! it saw.

use std::collections::{BTreeMap, HashMap};
use std::sync::{Mutex, RwLock};

use ruma::push::{PushConditionPowerLevelsCtx, PushConditionRoomCtx, Ruleset};
use ruma::serde::Raw;
use ruma::{Int, OwnedRoomId, OwnedUserId, RoomId, RoomVersionId, UInt, UserId};
use serde_json::{Value, json};

/// Key of the proxy's note on a room's counts: what it found.
pub const COUNTS_MARKER: &str = "io.github.bhwdev.nnmatrix.e2ee.counts";

/// The most events since the read receipt kept per room.
const MAX_TRACKED: usize = 500;

#[derive(Default)]
pub struct Counts {
    /// The user's push rules (`m.push_rules` account data), once seen.
    push_rules: RwLock<Option<Ruleset>>,
    rooms: Mutex<HashMap<OwnedRoomId, RoomCounts>>,
}

#[derive(Default)]
struct RoomCounts {
    /// `m.room.create`: (room version, creators).
    create: Option<(RoomVersionId, Vec<OwnedUserId>)>,
    /// `m.room.power_levels` content.
    power_levels: Option<Value>,
    /// The user's display name in the room.
    own_displayname: Option<String>,
    member_count: Option<u64>,
    /// Events of others since the user's read receipt, in order:
    /// (event ID, notifies, highlights).
    since_read: Vec<(String, bool, bool)>,
    /// The last counts the homeserver gave, as `unread_notifications`.
    server: Option<Value>,
}

impl RoomCounts {
    fn found(&self) -> (u64, u64) {
        let notify = self.since_read.iter().filter(|(_, n, _)| *n).count() as u64;
        let highlight = self.since_read.iter().filter(|(_, _, h)| *h).count() as u64;
        (notify, highlight)
    }
}

impl Counts {
    /// Take the user's push rules from `m.push_rules` account data CONTENT.
    pub fn note_push_rules(&self, content: &Value) {
        match serde_json::from_value::<Ruleset>(content["global"].clone()) {
            Ok(rules) => *self.push_rules.write().unwrap() = Some(rules),
            Err(e) => tracing::warn!(error = %e, "ignoring unreadable push rules"),
        }
    }

    pub fn has_push_rules(&self) -> bool {
        self.push_rules.read().unwrap().is_some()
    }

    /// Learn what the push rules need from a room's state EVENT.
    pub fn note_state(&self, user_id: &UserId, room_id: &RoomId, event: &Value) {
        let mut rooms = self.rooms.lock().unwrap();
        let room = rooms.entry(room_id.to_owned()).or_default();
        match event["type"].as_str() {
            Some("m.room.create") => {
                let version = event["content"]["room_version"]
                    .as_str()
                    .unwrap_or("1")
                    .try_into()
                    .unwrap_or(RoomVersionId::V1);
                let creators = std::iter::once(&event["sender"])
                    .chain(
                        event["content"]["additional_creators"]
                            .as_array()
                            .into_iter()
                            .flatten(),
                    )
                    .filter_map(|creator| creator.as_str()?.parse().ok())
                    .collect();
                room.create = Some((version, creators));
            }
            Some("m.room.power_levels") => room.power_levels = Some(event["content"].clone()),
            Some("m.room.member") if event["state_key"] == user_id.as_str() => {
                room.own_displayname = event["content"]["displayname"]
                    .as_str()
                    .map(ToOwned::to_owned);
            }
            _ => {}
        }
    }

    pub fn note_member_count(&self, room_id: &RoomId, count: u64) {
        let mut rooms = self.rooms.lock().unwrap();
        rooms.entry(room_id.to_owned()).or_default().member_count = Some(count);
    }

    /// Evaluate the push rules on the decrypted timeline EVENTS of an
    /// encrypted room.  An event of the user's own counts as reading
    /// everything before it.
    pub async fn note_timeline(&self, user_id: &UserId, room_id: &RoomId, events: &[Value]) {
        let Some(rules) = self.push_rules.read().unwrap().clone() else {
            return;
        };
        for event in events {
            let Some(event_id) = event["event_id"].as_str() else {
                continue;
            };
            if event["sender"] == user_id.as_str() {
                self.read_up_to(room_id, None);
                continue;
            }
            // Only events the proxy decrypted: the homeserver counted the rest.
            if event.pointer("/unsigned/io.github.bhwdev.nnmatrix.e2ee/decrypted")
                != Some(&Value::Bool(true))
            {
                continue;
            }
            let context = self.context(user_id, room_id);
            let Ok(raw) = serde_json::value::to_raw_value(event) else {
                continue;
            };
            let raw: Raw<Value> = Raw::from_json(raw);
            let actions = rules.get_actions(&raw, &context).await;
            let notify = actions.iter().any(|action| action.should_notify());
            let highlight = actions.iter().any(|action| action.is_highlight());
            let mut rooms = self.rooms.lock().unwrap();
            let room = rooms.entry(room_id.to_owned()).or_default();
            if room.since_read.iter().any(|(id, _, _)| id == event_id) {
                continue;
            }
            room.since_read
                .push((event_id.to_owned(), notify, highlight));
            if room.since_read.len() > MAX_TRACKED {
                room.since_read.remove(0);
            }
        }
    }

    /// Take an `m.receipt` event's CONTENT: the user's own read receipt
    /// (public or private) means everything up to its event is read.
    pub fn note_receipt(&self, user_id: &UserId, room_id: &RoomId, content: &Value) {
        let Some(content) = content.as_object() else {
            return;
        };
        for (event_id, receipts) in content {
            let own = ["m.read", "m.read.private"]
                .iter()
                .any(|kind| receipts[kind].get(user_id.as_str()).is_some());
            if own {
                self.read_up_to(room_id, Some(event_id));
            }
        }
    }

    /// Forget the events up to EVENT_ID (or all, if None or unknown).
    fn read_up_to(&self, room_id: &RoomId, event_id: Option<&str>) {
        let mut rooms = self.rooms.lock().unwrap();
        let Some(room) = rooms.get_mut(room_id) else {
            return;
        };
        match event_id.and_then(|id| room.since_read.iter().position(|(e, _, _)| e == id)) {
            Some(position) => {
                room.since_read.drain(..=position);
            }
            None => room.since_read.clear(),
        }
    }

    /// The push rule context of a room, from what is known of it.
    fn context(&self, user_id: &UserId, room_id: &RoomId) -> PushConditionRoomCtx {
        let rooms = self.rooms.lock().unwrap();
        let room = rooms.get(room_id);
        let member_count = room
            .and_then(|room| room.member_count)
            .and_then(UInt::new)
            .unwrap_or(UInt::from(2u32));
        let displayname = room
            .and_then(|room| room.own_displayname.clone())
            .unwrap_or_else(|| user_id.localpart().to_owned());
        let context = PushConditionRoomCtx::new(
            room_id.to_owned(),
            member_count,
            user_id.to_owned(),
            displayname,
        );
        match room.and_then(power_levels_context) {
            Some(power_levels) => context.with_power_levels(power_levels),
            None => context,
        }
    }

    /// Correct the counts of an encrypted room's entry ROOM in a sync
    /// response: put the homeserver's (as given now, or last) and what the
    /// proxy found together, as `unread_notifications`.  For a sliding sync
    /// entry, FLAT says the homeserver gives them flat, as
    /// `notification_count` and `highlight_count`, and an entry without
    /// counts gets some only if what was found raises them.
    pub fn correct(&self, room_id: &RoomId, room: &mut Value) {
        let Some(room) = room.as_object_mut() else {
            return;
        };
        let given = room.get("unread_notifications").cloned().or_else(|| {
            (room.contains_key("notification_count") || room.contains_key("highlight_count")).then(
                || {
                    json!({
                        "notification_count": room.get("notification_count").cloned()
                            .unwrap_or(json!(0)),
                        "highlight_count": room.get("highlight_count").cloned()
                            .unwrap_or(json!(0)),
                    })
                },
            )
        });
        let mut rooms = self.rooms.lock().unwrap();
        let entry = rooms.entry(room_id.to_owned()).or_default();
        if given.is_some() {
            entry.server = given.clone();
        }
        let (notify, highlight) = entry.found();
        let server = given.clone().or_else(|| entry.server.clone());
        let server_notify = server
            .as_ref()
            .and_then(|s| s["notification_count"].as_u64())
            .unwrap_or(0);
        let server_highlight = server
            .as_ref()
            .and_then(|s| s["highlight_count"].as_u64())
            .unwrap_or(0);
        let corrected_highlight = server_highlight.max(highlight);
        let corrected_notify = server_notify.max(notify).max(corrected_highlight);
        if given.is_none()
            && corrected_highlight == server_highlight
            && corrected_notify == server_notify
        {
            // Nothing to say that the client does not know.
            return;
        }
        room.remove("notification_count");
        room.remove("highlight_count");
        room.insert(
            "unread_notifications".to_owned(),
            json!({ "notification_count": corrected_notify, "highlight_count": corrected_highlight }),
        );
        room.insert(
            COUNTS_MARKER.to_owned(),
            json!({ "found": { "notification_count": notify, "highlight_count": highlight } }),
        );
    }
}

/// Take the user's push rules from global account data EVENTS, if there.
pub fn note_account_data(ctx: &crate::session::AccountContext, events: &[Value]) {
    for event in events {
        if event["type"] == "m.push_rules" {
            ctx.counts.note_push_rules(&event["content"]);
        }
    }
}

/// Without push rules from account data yet, fetch them (in the background).
pub fn fetch_push_rules_if_unknown(ctx: &std::sync::Arc<crate::session::AccountContext>) {
    if ctx.counts.has_push_rules() {
        return;
    }
    let ctx = ctx.clone();
    tokio::spawn(async move {
        match ctx
            .upstream
            .json_request(
                reqwest::Method::GET,
                "/_matrix/client/v3/pushrules/",
                &ctx.token,
                None,
            )
            .await
        {
            Ok((status, body)) if status.is_success() => {
                if !ctx.counts.has_push_rules() {
                    ctx.counts.note_push_rules(&body);
                }
            }
            Ok((status, _)) => tracing::debug!(%status, "could not fetch push rules"),
            Err(e) => tracing::debug!(error = %e, "could not fetch push rules"),
        }
    });
}

/// Count the decrypted TIMELINE of ROOM (if encrypted), with the user's
/// read RECEIPTS (`m.receipt` event contents) applied after, and correct
/// the room's ENTRY in a sync response.
pub async fn count_room(
    ctx: &crate::session::AccountContext,
    room_id: &RoomId,
    timeline: &[Value],
    receipts: &[Value],
    entry: &mut Value,
) {
    if !matches!(ctx.olm.room_settings(room_id).await, Ok(Some(_))) {
        return;
    }
    ctx.counts
        .note_timeline(&ctx.user_id, room_id, timeline)
        .await;
    for content in receipts {
        ctx.counts.note_receipt(&ctx.user_id, room_id, content);
    }
    ctx.counts.correct(room_id, entry);
}

/// The power levels part of the push rule context: who may notify the room.
fn power_levels_context(room: &RoomCounts) -> Option<PushConditionPowerLevelsCtx> {
    let content = room.power_levels.as_ref()?;
    let int = |value: &Value| value.as_i64().and_then(Int::new);
    let users: BTreeMap<OwnedUserId, Int> = content["users"]
        .as_object()
        .into_iter()
        .flatten()
        .filter_map(|(user, level)| Some((user.parse().ok()?, int(level)?)))
        .collect();
    let users_default = int(&content["users_default"]).unwrap_or_default();
    let notifications =
        serde_json::from_value(content["notifications"].clone()).unwrap_or_default();
    let (version, creators) = room.create.clone()?;
    let rules = version.rules()?;
    Some(PushConditionPowerLevelsCtx::new(
        users,
        users_default,
        notifications,
        ruma::room_version_rules::RoomPowerLevelsRules::new(&rules.authorization, creators),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A decrypted message; one whose BODY contains "me" mentions @me:x.
    fn decrypted_message(id: &str, sender: &str, body: &str) -> Value {
        let mentions: Vec<&str> = if body.contains("me") {
            vec!["@me:x"]
        } else {
            vec![]
        };
        json!({
            "type": "m.room.message", "event_id": id, "sender": sender, "origin_server_ts": 1,
            "content": { "msgtype": "m.text", "body": body,
                         "m.mentions": { "user_ids": mentions } },
            "unsigned": { "io.github.bhwdev.nnmatrix.e2ee": { "decrypted": true } },
        })
    }

    #[tokio::test]
    async fn decrypted_mentions_highlight_until_read() {
        let me = ruma::user_id!("@me:x");
        let room = ruma::room_id!("!r:x");
        let counts = Counts::default();
        counts.note_push_rules(&json!({ "global": Ruleset::server_default(me) }));
        counts.note_member_count(room, 3);
        counts
            .note_timeline(
                me,
                room,
                &[
                    decrypted_message("$1", "@bob:x", "hello"),
                    decrypted_message("$2", "@bob:x", "hey me, look"),
                    json!({ "type": "m.room.encrypted", "event_id": "$3", "sender": "@bob:x" }),
                ],
            )
            .await;
        // The homeserver counted three, none highlighted.
        let mut entry = json!({ "notification_count": 3, "highlight_count": 0 });
        counts.correct(room, &mut entry);
        assert_eq!(entry["unread_notifications"]["highlight_count"], 1);
        assert_eq!(entry["unread_notifications"]["notification_count"], 3);
        assert!(entry.get("highlight_count").is_none());
        // An entry without counts gets them, since the proxy has news.
        let mut entry = json!({ "timeline": [] });
        counts.correct(room, &mut entry);
        assert_eq!(entry["unread_notifications"]["highlight_count"], 1);
        // Read up to the mention: no highlight any more.
        counts.note_receipt(
            me,
            room,
            &json!({ "$2": { "m.read.private": { "@me:x": {} } } }),
        );
        let mut entry =
            json!({ "unread_notifications": { "notification_count": 0, "highlight_count": 0 } });
        counts.correct(room, &mut entry);
        assert_eq!(entry["unread_notifications"]["highlight_count"], 0);
        // Nothing to say: the entry stays as it is.
        let mut entry = json!({ "timeline": [] });
        counts.correct(room, &mut entry);
        assert!(entry.get("unread_notifications").is_none());
    }

    #[tokio::test]
    async fn own_messages_read_what_came_before() {
        let me = ruma::user_id!("@me:x");
        let room = ruma::room_id!("!r:x");
        let counts = Counts::default();
        counts.note_push_rules(&json!({ "global": Ruleset::server_default(me) }));
        counts
            .note_timeline(me, room, &[decrypted_message("$1", "@bob:x", "me?")])
            .await;
        counts
            .note_timeline(me, room, &[decrypted_message("$2", "@me:x", "yes")])
            .await;
        let mut entry = json!({ "notification_count": 0, "highlight_count": 0 });
        counts.correct(room, &mut entry);
        assert_eq!(entry["unread_notifications"]["highlight_count"], 0);
    }

    #[test]
    fn power_levels_context_from_state() {
        let me = ruma::user_id!("@me:x");
        let room = ruma::room_id!("!r:x");
        let counts = Counts::default();
        counts.note_state(
            me,
            room,
            &json!({ "type": "m.room.create", "state_key": "", "sender": "@bob:x",
                     "content": { "room_version": "11" } }),
        );
        counts.note_state(
            me,
            room,
            &json!({ "type": "m.room.power_levels", "state_key": "",
                     "content": { "users": { "@bob:x": 100 }, "users_default": 0 } }),
        );
        counts.note_state(
            me,
            room,
            &json!({ "type": "m.room.member", "state_key": "@me:x",
                     "content": { "membership": "join", "displayname": "Me Myself" } }),
        );
        let context = counts.context(me, room);
        assert_eq!(context.user_display_name, "Me Myself");
        let power_levels = context.power_levels.unwrap();
        assert_eq!(power_levels.users[ruma::user_id!("@bob:x")], Int::from(100));
    }
}
