;;; nnmatrix-codec.el --- Sliding sync wire formats  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; What requests to sync look like, and what their responses say, in the
;; two ways nnmatrix syncs.  Both responses are made into the same plist,
;; which `nnmatrix-store-ingest' takes.
;;
;; `sss' is simplified sliding sync (MSC4186) in its unstable form, at
;; /_matrix/client/unstable/org.matrix.simplified_msc3575/sync, as Tuwunel
;; and Synapse serve it.  `v3' is /v3/sync, for other homeservers.

;;; Code:

(require 'cl-lib)
(require 'seq)

(require 'nnmatrix-api)

(defconst nnmatrix-codec-timeline-limit 20
  "How many of a room's latest events a response has at most.
Constant: a homeserver may send all rooms again when it grows.")

(defconst nnmatrix-codec-required-state
  [["m.room.name" ""] ["m.room.canonical_alias" ""] ["m.room.encryption" ""]
   ["m.bridge" "*"] ["uk.half-shot.bridge" "*"]
   ["m.room.member" "$LAZY"] ["m.room.member" "$ME"]]
  "The room state sliding sync asks for.
$LAZY is the members who sent the events, $ME the user.")

(defconst nnmatrix-codec--v3-filter
  `((presence (types . []))
    (room (timeline (limit . ,nnmatrix-codec-timeline-limit) (lazy_load_members . t))
          (state (lazy_load_members . t)
                 (types . ["m.room.name" "m.room.canonical_alias" "m.room.encryption"
                           "m.bridge" "uk.half-shot.bridge" "m.room.member"]))
          (ephemeral (types . ["m.receipt"]))))
  "The filter of /v3/sync.")

;;;; Requests

(defun nnmatrix-codec-request (protocol pos timeout range-end)
  "Return the arguments of `nnmatrix-api' for a sync by PROTOCOL.
That is (ENDPOINT KEY VALUE ...).  POS is where the last one ended,
or nil; TIMEOUT how many milliseconds the homeserver may wait for
news; RANGE-END the last room sliding sync's list covers."
  (pcase protocol
    ('sss
     (list "org.matrix.simplified_msc3575/sync" :version "unstable" :method 'post
           :params (and pos `(("pos" ,pos) ("timeout" ,(number-to-string timeout))))
           :data `((conn_id . "nnmatrix")
                   (lists (all (ranges . [[0 ,range-end]])
                               (timeline_limit . ,nnmatrix-codec-timeline-limit)
                               (required_state . ,nnmatrix-codec-required-state)))
                   (extensions (account_data (enabled . t))
                               (receipts (enabled . t))))))
    ('v3
     (list "sync" :params `(("filter" ,(nnmatrix-json-encode nnmatrix-codec--v3-filter))
                            ,@(and pos `(("since" ,pos) ("timeout" ,(number-to-string timeout)))))))))

;;;; Responses

(defun nnmatrix-codec-response (protocol response)
  "Return RESPONSE to a sync by PROTOCOL as a plist.
:pos, where the next one goes on; :rooms, a list of plists (see
`nnmatrix-codec--sss-room'); :account-data, a vector of events;
:room-account-data and :receipts, alists of room IDs to vectors of
events; and :count, how many rooms sliding sync's list has."
  (pcase protocol
    ('sss
     (let-alist response
       (list :pos .pos
             :count .lists.all.count
             :rooms (cl-loop for (id . room) in .rooms
                             collect (nnmatrix-codec--sss-room (symbol-name id) room))
             :account-data .extensions.account_data.global
             :room-account-data (cl-loop for (id . events) in .extensions.account_data.rooms
                                         collect (cons (symbol-name id) events))
             :receipts (cl-loop for (id . event) in .extensions.receipts.rooms
                                collect (cons (symbol-name id) (vector event))))))
    ('v3
     (let-alist response
       (list :pos .next_batch
             :rooms (nconc (cl-loop for (id . room) in .rooms.join
                                    collect (nnmatrix-codec--v3-room (symbol-name id) room 'join))
                           (cl-loop for (id . room) in .rooms.leave
                                    collect (nnmatrix-codec--v3-room (symbol-name id) room 'leave)))
             :account-data .account_data.events
             :room-account-data (cl-loop for (id . room) in .rooms.join
                                         for events = (nnmatrix-get room 'account_data 'events)
                                         when events collect (cons (symbol-name id) events))
             :receipts (cl-loop for (id . room) in .rooms.join
                                for events = (nnmatrix-get room 'ephemeral 'events)
                                when events collect (cons (symbol-name id) events)))))))

(defun nnmatrix-codec--sss-room (id room)
  "Return ROOM, called ID, of a sliding sync response as a plist.
:id, :membership (`join', `invite', `leave', `ban', `knock' or nil),
:initial (the room is sent as if new), :name, :dm (t, `:false' or
nil), :required-state and :timeline (vectors of events),
:prev-batch, :limited (events are missing before the timeline),
:counts, and :synthetic (made by the E2EE proxy, to carry
repairs).  What the response omits is nil, meaning unchanged."
  (let-alist room
    (list :id id
          :membership (cond (.membership (intern .membership))
                            ((or .invite_state .stripped_state) 'invite)
                            ((or .timeline .required_state) 'join))
          :initial (eq t .initial)
          :name (if (stringp .name) .name
                  (nnmatrix-codec--heroes-name .heroes))
          :dm .is_dm
          :required-state .required_state :timeline .timeline
          :prev-batch (and (stringp .prev_batch) .prev_batch)
          :limited (eq t .limited)
          ;; Nested (as in /v3/sync) or flat (as in later Ruma).
          :counts (or (nnmatrix-get room 'unread_notifications)
                      (and (or .notification_count .highlight_count)
                           `((notification_count . ,(or .notification_count 0)))))
          :synthetic (eq t (alist-get 'io.github.bhwdev.nnmatrix.e2ee.synthetic room)))))

(defun nnmatrix-codec--heroes-name (heroes)
  "Return a name for a room made of HEROES, some of its members, or nil."
  (let ((names (cl-loop for hero across (if (vectorp heroes) heroes [])
                        for name = (or (nnmatrix-get hero 'displayname) (nnmatrix-get hero 'user_id))
                        when (stringp name) collect name)))
    (and names (string-join names ", "))))

(defun nnmatrix-codec--v3-room (id room membership)
  "Return ROOM, called ID, of a /v3/sync response as a plist.
MEMBERSHIP is the user's.  See `nnmatrix-codec--sss-room'."
  (let-alist room
    (list :id id :membership membership
          :name (nnmatrix-codec--heroes-name
                 (vconcat (mapcar (lambda (user-id) `((user_id . ,user-id)))
                                  (nnmatrix-get room 'summary 'm.heroes))))
          :required-state .state.events :timeline .timeline.events
          :prev-batch (and (stringp .timeline.prev_batch) .timeline.prev_batch)
          :limited (eq t .timeline.limited)
          :counts .unread_notifications)))

(provide 'nnmatrix-codec)

;;; nnmatrix-codec.el ends here
