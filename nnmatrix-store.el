;;; nnmatrix-store.el --- The local store of rooms and messages  -*- lexical-binding: t; -*-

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

;; One SQLite file per account holds its rooms, messages, article numbers
;; and read state.  Gnus is answered from here alone, so that scanning and
;; entering groups never wait for the network.  Nothing here makes requests.
;;
;; Every event of a timeline gets a place in its room's order (`ord'), those
;; that are no messages too, since receipts may name them.  New events go up
;; from the last, older ones down from a gap: a place above which the
;; events are stored and below which some are missing, with the token to
;; fetch them by.  The beginning of what is stored of a room is one, too.
;;
;; A message is an article of its room's group.  Its number is never given
;; to another: new articles count up from 1,000,001, older ones down.
;;
;; Edits, reactions and redactions are kept beside the messages, and applied
;; when these are read: they may arrive first.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sqlite)
(require 'subr-x)
(require 'ucs-normalize)

(require 'nnmatrix-api)
(require 'nnmatrix-event)

;;;; Options

(defcustom nnmatrix-conversation-silence (* 8 60 60)
  "Seconds of silence after which a room's next message begins a conversation.
Messages that are neither replies nor in a thread belong to their
room's current conversation, which Gnus shows as a thread."
  :type 'natnum
  :group 'nnmatrix)

(defcustom nnmatrix-group-rules nil
  "Which group each room's messages go to.
An alist of (PREDICATE . GROUP); the first whose PREDICATE holds is
used.  A room none holds for goes to the group of its network (see
`nnmatrix-networks').

PREDICATE is a room ID, a regexp matching the room's name, or a
function called with a plist of the room's :id, :name, :network
\(the group's name of it), :protocol, :channel (the bridge's ID of
the conversation there), :direct and :encrypted.

GROUP is a group's name, or t for a group of the room's own, named
after it.  Names are made of ASCII letters, digits, and the
characters - + _ & and ., or Gnus asks about them at each post.

After a change, the rooms move when the server is next opened.
Messages keep whether they are read, but not their ticks, which
Gnus keeps by article number."
  :type '(alist :key-type (choice (string :tag "Room ID, or regexp of its name") function)
                :value-type (choice (const :tag "A group of its own" t) (string :tag "Group")))
  :group 'nnmatrix)

(defcustom nnmatrix-networks
  '(("facebookgo" . "facebook") ("facebook" . "facebook")
    ("instagramgo" . "instagram") ("instagram" . "instagram")
    ("gvoice" . "google-voice") ("googlevoice" . "google-voice")
    ("gmessages" . "sms") ("gmessages-sms" . "sms") ("imessage" . "imessage")
    ("googlechat" . "google-chat") ("slackgo" . "slack") ("slack" . "slack")
    ("whatsapp" . "whatsapp") ("signal" . "signal") ("signalgo" . "signal")
    ("telegram" . "telegram") ("telegramgo" . "telegram")
    ("discord" . "discord") ("discordgo" . "discord") ("linkedin" . "linkedin")
    ("twitter" . "twitter") ("irc" . "irc"))
  "Group names of the networks rooms are bridged to, by the bridge's protocol.
A network not listed gets a name made from its own.  Rooms that are
not bridged go to the group \"matrix\"."
  :type '(alist :key-type (string :tag "Protocol") :value-type (string :tag "Group"))
  :group 'nnmatrix)

;;;; The database

(cl-defstruct nnmatrix-store
  "An account's open store."
  db file user-id epoch
  (changed nil :documentation "Groups changed since last asked.")
  (push-cache nil :documentation "The user's push rules, parsed, or `none'; nil until read."))

(defconst nnmatrix-store--version 2
  "Version of the tables.")

(defconst nnmatrix-store--first-number 1000001
  "Number of a group's first article.")

(defconst nnmatrix-store--gap-width 1000000
  "Places left free in a room's order where events are missing.")

(defconst nnmatrix-store--schema
  '("CREATE TABLE meta (key TEXT PRIMARY KEY, value) WITHOUT ROWID"
    "CREATE TABLE room (
       id TEXT PRIMARY KEY, grp TEXT, name TEXT, alias TEXT, server_name TEXT,
       protocol TEXT, network TEXT, channel TEXT,
       direct INTEGER NOT NULL DEFAULT 0, dm INTEGER NOT NULL DEFAULT 0,
       encrypted INTEGER NOT NULL DEFAULT 0, joined INTEGER NOT NULL DEFAULT 1,
       read_ord INTEGER,                   -- read up to here elsewhere
       read_eid TEXT, read_ts INTEGER,     -- or to an event still missing
       receipt TEXT,                       -- the last receipt we sent
       ack TEXT,                           -- one to send
       stale INTEGER NOT NULL DEFAULT 0)   -- newest events to be fetched"
    "CREATE TABLE member (room TEXT NOT NULL, user TEXT NOT NULL, name TEXT,
       PRIMARY KEY (room, user)) WITHOUT ROWID"
    "CREATE TABLE event (
       id INTEGER PRIMARY KEY, eid TEXT NOT NULL UNIQUE, room TEXT NOT NULL,
       ord INTEGER NOT NULL, ts INTEGER NOT NULL, sender TEXT, type TEXT,
       content TEXT,                       -- of messages only, as is conv
       text TEXT, thread TEXT, parent TEXT, conv TEXT,
       utd INTEGER NOT NULL DEFAULT 0, encrypted INTEGER NOT NULL DEFAULT 0,
       mention INTEGER NOT NULL DEFAULT 0)"
    "CREATE UNIQUE INDEX event_place ON event (room, ord)"
    "CREATE INDEX event_conv ON event (conv) WHERE conv IS NOT NULL"
    "CREATE INDEX event_thread ON event (thread) WHERE thread IS NOT NULL"
    "CREATE TABLE edit (eid TEXT PRIMARY KEY, target TEXT NOT NULL, sender TEXT,
       ts INTEGER, content TEXT, encrypted INTEGER) WITHOUT ROWID"
    "CREATE INDEX edit_target ON edit (target)"
    "CREATE TABLE reaction (eid TEXT PRIMARY KEY, target TEXT NOT NULL, sender TEXT,
       key TEXT, ts INTEGER) WITHOUT ROWID"
    "CREATE INDEX reaction_target ON reaction (target)"
    "CREATE TABLE redaction (target TEXT PRIMARY KEY, sender TEXT, ts INTEGER,
       reason TEXT) WITHOUT ROWID"
    "CREATE TABLE grp (name TEXT PRIMARY KEY, title TEXT, room TEXT, -- whose own it is
       low INTEGER NOT NULL, high INTEGER NOT NULL, created INTEGER NOT NULL) WITHOUT ROWID"
    "CREATE TABLE article (grp TEXT NOT NULL, num INTEGER NOT NULL, event INTEGER NOT NULL UNIQUE,
       read INTEGER NOT NULL, PRIMARY KEY (grp, num)) WITHOUT ROWID"
    "CREATE INDEX article_unread ON article (grp, num) WHERE read = 0"
    "CREATE TABLE gap (room TEXT NOT NULL, ord INTEGER NOT NULL, token TEXT,
       PRIMARY KEY (room, ord)) WITHOUT ROWID"
    "CREATE VIRTUAL TABLE event_fts USING fts5 (text, who, room,
       tokenize = 'unicode61 remove_diacritics 2')")
  "Statements that make the tables.")

(defun nnmatrix-store--execute (store statement &rest values)
  "Execute STATEMENT with VALUES in STORE; return how many rows it changed."
  (sqlite-execute (nnmatrix-store-db store) statement values))

(defun nnmatrix-store--select (store query &rest values)
  "Return the rows of QUERY with VALUES in STORE."
  (sqlite-select (nnmatrix-store-db store) query values))

(defun nnmatrix-store--row (store query &rest values)
  "Return the first row of QUERY with VALUES in STORE."
  (car (sqlite-select (nnmatrix-store-db store) query values)))

(defun nnmatrix-store--value (store query &rest values)
  "Return the first column of the first row of QUERY with VALUES in STORE."
  (caar (sqlite-select (nnmatrix-store-db store) query values)))

(defvar nnmatrix-store--in-transaction nil
  "Non-nil inside `nnmatrix-store-transaction'.")

(defmacro nnmatrix-store-transaction (store &rest body)
  "Evaluate BODY as one transaction in STORE, undone if it signals.
Nothing in BODY may wait, or another transaction could begin inside."
  (declare (indent 1) (debug t))
  (let ((db (make-symbol "db")) (done (make-symbol "done")))
    `(if nnmatrix-store--in-transaction
         (progn ,@body)
       (let ((,db (nnmatrix-store-db ,store)) (,done nil)
             (nnmatrix-store--in-transaction t))
         (sqlite-execute ,db "BEGIN IMMEDIATE")
         (unwind-protect
             (prog1 (progn ,@body)
               (sqlite-execute ,db "COMMIT")
               (setq ,done t))
           (unless ,done
             (ignore-errors (sqlite-execute ,db "ROLLBACK"))))))))

(defun nnmatrix-store--upgrade (store version)
  "Bring the tables of STORE, made by an nnmatrix with VERSION of them, up to date."
  (nnmatrix-store-transaction store
    (when (< version 2)
      (nnmatrix-store--execute store "ALTER TABLE room ADD COLUMN channel TEXT")
      ;; Without a position, the next sync tells the state of every room
      ;; again, and with it this.
      (nnmatrix-store--execute store "DELETE FROM meta WHERE key = 'pos'"))
    (nnmatrix-store--execute store (format "PRAGMA user_version = %d" nnmatrix-store--version))))

(defun nnmatrix-store-open (file user-id)
  "Open the store of USER-ID in FILE, making it if there is none."
  (unless (sqlite-available-p)
    (error "Nnmatrix: This Emacs has no SQLite"))
  (with-file-modes #o700
    (make-directory (file-name-directory file) t))
  ;; Made before SQLite would, so that it is never readable by others.
  (unless (file-exists-p file)
    (with-file-modes #o600
      (write-region "" nil file nil 'silent)))
  (let* ((db (sqlite-open file))
         (store (make-nnmatrix-store :db db :file file :user-id user-id))
         (done nil))
    (unwind-protect
        (progn
          (sqlite-execute db "PRAGMA foreign_keys = OFF")
          (sqlite-pragma db "busy_timeout = 2000")
          (let ((version (caar (sqlite-select db "PRAGMA user_version"))))
            (cond
             ((zerop version)
              (nnmatrix-store-transaction store
                (dolist (statement nnmatrix-store--schema)
                  (sqlite-execute db statement))
                (nnmatrix-store-set-meta store "user" user-id)
                (nnmatrix-store-set-meta
                 store "epoch" (substring (secure-hash 'sha256 (format "%S%S%S" (current-time)
                                                                       (emacs-pid) (random)))
                                          0 12))
                (sqlite-execute db (format "PRAGMA user_version = %d" nnmatrix-store--version))))
             ((> version nnmatrix-store--version)
              (error "Nnmatrix: %s is of version %s, made by a newer nnmatrix" file version))
             ((< version nnmatrix-store--version)
              (nnmatrix-store--upgrade store version))))
          (unless (equal (nnmatrix-store-meta store "user") user-id)
            (error "Nnmatrix: %s is the store of %s" file (nnmatrix-store-meta store "user")))
          (setf (nnmatrix-store-epoch store) (nnmatrix-store-meta store "epoch"))
          (setq done t)
          store)
      (unless done
        (sqlite-close db)))))

(defun nnmatrix-store-live-p (store)
  "Whether STORE is open."
  (and store (nnmatrix-store-db store) t))

(defun nnmatrix-store-close (store)
  "Close STORE."
  (when (nnmatrix-store-live-p store)
    (sqlite-close (nnmatrix-store-db store))
    (setf (nnmatrix-store-db store) nil)))

(defun nnmatrix-store-meta (store key)
  "Return the value of KEY in STORE."
  (nnmatrix-store--value store "SELECT value FROM meta WHERE key = ?" key))

(defun nnmatrix-store-set-meta (store key value)
  "Set the value of KEY in STORE to VALUE."
  (nnmatrix-store--execute store "INSERT OR REPLACE INTO meta VALUES (?, ?)" key value))

(defun nnmatrix-store--changed (store group)
  "Note that GROUP has changed in STORE."
  (when group
    (cl-pushnew group (nnmatrix-store-changed store) :test #'equal)))

(defun nnmatrix-store-take-changed (store)
  "Return the groups changed in STORE since this was last asked."
  (prog1 (nnmatrix-store-changed store)
    (setf (nnmatrix-store-changed store) nil)))

;;;; Rooms and groups

(defconst nnmatrix-store--room-name "COALESCE(r.name, r.alias, r.server_name, r.id)"
  "SQL for the name of the room r.")

(defun nnmatrix-store-room (store room-id)
  "Return the room ROOM-ID of STORE as a plist, or nil.
Its :name, :group, :protocol, :network (the group's name of it),
:channel (what the bridge calls the conversation), :direct,
:encrypted and :joined."
  (pcase (nnmatrix-store--row
          store (concat "SELECT " nnmatrix-store--room-name ", grp, protocol, network, channel,
                         direct OR dm, encrypted, joined FROM room r WHERE id = ?")
          room-id)
    (`(,name ,group ,protocol ,network ,channel ,direct ,encrypted ,joined)
     (list :id room-id :name name :group group :protocol protocol
           :network (nnmatrix-store--network protocol network) :channel channel
           :direct (eql direct 1) :encrypted (eql encrypted 1) :joined (eql joined 1)))))

(defun nnmatrix-store-rooms (store)
  "Return the rooms of STORE the user is in, as `nnmatrix-store-room' does.
With the time of the last message there is of each, in milliseconds,
as :latest, or nil if there is none.  Those with the latest come
first, and those with none last, by name."
  (mapcar (pcase-lambda (`(,id ,latest))
            (append (nnmatrix-store-room store id) (list :latest latest)))
          (nnmatrix-store--select
           store (concat "SELECT id, (SELECT ts FROM event WHERE room = r.id AND conv IS NOT NULL
                                      ORDER BY ord DESC LIMIT 1) AS latest
                          FROM room r WHERE joined = 1 ORDER BY latest DESC, "
                         nnmatrix-store--room-name " COLLATE NOCASE"))))

(defun nnmatrix-store--slug (string)
  "Return STRING as a part of a group's name, or nil if nothing is left of it."
  (let ((slug (string-trim
               (replace-regexp-in-string
                (rx (+ (not (in "a-z0-9")))) "-"
                ;; Without the accents.
                (downcase (concat (seq-remove (lambda (char)
                                                (memq (get-char-code-property char 'general-category)
                                                      '(Mn Mc Me)))
                                              (ucs-normalize-NFKD-string string)))))
               "-+" "-+")))
    (and (not (string-empty-p slug)) (string-trim (substring slug 0 (min 40 (length slug))) "-+" "-+"))))

(defun nnmatrix-store--network (protocol name)
  "Return the group's name of the network of PROTOCOL, which calls itself NAME."
  (cond ((null protocol) "matrix")
        ((cdr (assoc protocol nnmatrix-networks)))
        ((nnmatrix-store--slug (or name protocol)))
        (t "bridged")))

(defun nnmatrix-store--rule (room)
  "Return what `nnmatrix-group-rules' say of ROOM: a group's name, or t."
  (or (cl-loop for (predicate . group) in nnmatrix-group-rules
               when (cond ((functionp predicate) (funcall predicate room))
                          ((string-prefix-p "!" predicate) (equal predicate (plist-get room :id)))
                          (t (string-match-p predicate (plist-get room :name))))
               return group)
      (plist-get room :network)))

(defun nnmatrix-store--ensure-group (store name title &optional room-id)
  "Make the group NAME, called TITLE, in STORE unless there is one.
It is ROOM-ID's own if that is non-nil."
  (nnmatrix-store--execute store "INSERT OR IGNORE INTO grp VALUES (?, ?, ?, ?, ?, ?)"
                           name title room-id nnmatrix-store--first-number
                           (1- nnmatrix-store--first-number) (floor (float-time)))
  name)

(defun nnmatrix-store--group-for (store room)
  "Return the group ROOM belongs to in STORE, which is made if need be."
  (let ((id (plist-get room :id)))
    (pcase (nnmatrix-store--rule room)
      ('t
       ;; Named once, whatever the room is called later.
       (or (nnmatrix-store--value store "SELECT name FROM grp WHERE room = ?" id)
           (let* ((base (concat (plist-get room :network) "."
                                (or (nnmatrix-store--slug (plist-get room :name))
                                    (concat "room-" (substring (secure-hash 'sha256 id) 0 6)))))
                  (name (cl-loop for n from 1
                                 for name = (if (= n 1) base (format "%s-%d" base n))
                                 unless (nnmatrix-store--value
                                         store "SELECT 1 FROM grp WHERE name = ?" name)
                                 return name)))
             (nnmatrix-store--ensure-group store name (plist-get room :name) id))))
      (group
       (nnmatrix-store--ensure-group
        store group (if (equal group (plist-get room :network))
                        (or (nnmatrix-store--value store "SELECT network FROM room WHERE id = ?" id)
                            "Matrix")
                      group))))))

(defun nnmatrix-store--new-number (store group older)
  "Return the number of a new article in GROUP of STORE, at its other end if OLDER."
  (nnmatrix-store--changed store group)
  (if older
      (progn
        (nnmatrix-store--execute store "UPDATE grp SET low = low - 1 WHERE name = ?" group)
        (nnmatrix-store--value store "SELECT low FROM grp WHERE name = ?" group))
    (nnmatrix-store--execute store "UPDATE grp SET high = high + 1 WHERE name = ?" group)
    (nnmatrix-store--value store "SELECT high FROM grp WHERE name = ?" group)))

(defun nnmatrix-store--assign-group (store room-id)
  "Put the room ROOM-ID of STORE, and its articles, where the rules say.
Return its group."
  (let* ((room (nnmatrix-store-room store room-id))
         (old (plist-get room :group))
         (new (nnmatrix-store--group-for store room)))
    (unless (equal old new)
      (nnmatrix-store--execute store "UPDATE room SET grp = ? WHERE id = ?" new room-id)
      (when old
        (pcase-dolist (`(,event ,read)
                       (nnmatrix-store--select
                        store "SELECT a.event, a.read FROM article a JOIN event e ON e.id = a.event
                               WHERE e.room = ? ORDER BY e.ord" room-id))
          (nnmatrix-store--execute store "DELETE FROM article WHERE event = ?" event)
          (nnmatrix-store--execute store "INSERT INTO article VALUES (?, ?, ?, ?)"
                                   new (nnmatrix-store--new-number store new nil) event read))
        (nnmatrix-store--changed store old)))
    new))

(defun nnmatrix-store-regroup (store)
  "Move STORE's rooms to the groups the rules now say."
  (nnmatrix-store-transaction store
    (pcase-dolist (`(,id) (nnmatrix-store--select store "SELECT id FROM room WHERE grp IS NOT NULL"))
      (nnmatrix-store--assign-group store id))))

(defun nnmatrix-store-groups (store)
  "Return STORE's groups with articles, as (NAME LOW HIGH TITLE CREATED) lists."
  (nnmatrix-store--select
   store "SELECT name, low, high, title, created FROM grp g
          WHERE high >= low AND EXISTS (SELECT 1 FROM article WHERE grp = g.name) ORDER BY name"))

(defun nnmatrix-store-group (store name)
  "Return the group NAME of STORE as (NAME LOW HIGH TITLE CREATED), or nil."
  (nnmatrix-store--row
   store "SELECT name, low, high, title, created FROM grp WHERE name = ?" name))

;;;; State

(defun nnmatrix-store--ensure-room (store room-id)
  "Make the room ROOM-ID in STORE unless there is one."
  (nnmatrix-store--execute store "INSERT OR IGNORE INTO room (id) VALUES (?)" room-id))

(defun nnmatrix-store--string (value)
  "Return VALUE if it is a string that says something."
  (and (stringp value) (not (string-blank-p value)) value))

(defun nnmatrix-store--apply-state (store room-id event &optional older)
  "Apply the state EVENT to the room ROOM-ID of STORE.
If OLDER, it is from before what is stored, and only fills in."
  (let* ((content (alist-get 'content event))
         (key (alist-get 'state_key event)))
    (cl-flet ((set-column (column value)
                (unless older
                  (nnmatrix-store--execute
                   store (format "UPDATE room SET %s = ? WHERE id = ?" column) value room-id))))
      (pcase (alist-get 'type event)
        ("m.room.name" (set-column "name" (nnmatrix-store--string (nnmatrix-get content 'name))))
        ("m.room.canonical_alias"
         (set-column "alias" (nnmatrix-store--string (nnmatrix-get content 'alias))))
        ("m.room.encryption" (when content (set-column "encrypted" 1)))
        ((or "m.bridge" "uk.half-shot.bridge")
         (when-let* ((protocol (nnmatrix-store--string (nnmatrix-get content 'protocol 'id))))
           (set-column "protocol" protocol)
           (set-column "channel" (nnmatrix-store--string (nnmatrix-get content 'channel 'id)))
           (set-column "network" (nnmatrix-store--string
                                  (nnmatrix-get content 'protocol 'displayname)))))
        ("m.room.member"
         (let ((name (nnmatrix-store--string (nnmatrix-get content 'displayname))))
           (when (and (equal key (nnmatrix-store-user-id store)) (not older))
             (set-column "joined" (if (member (nnmatrix-get content 'membership) '("leave" "ban"))
                                      0 1)))
           ;; Who leaves has no name in the event, but is still called so above.
           (when (and name (stringp key))
             (nnmatrix-store--execute
              store (if older "INSERT OR IGNORE INTO member VALUES (?, ?, ?)"
                      "INSERT OR REPLACE INTO member VALUES (?, ?, ?)")
              room-id key name))))))))

(defun nnmatrix-store-member-name (store room-id user-id)
  "Return what USER-ID is called in ROOM-ID of STORE, or nil."
  (nnmatrix-store--value store "SELECT name FROM member WHERE room = ? AND user = ?"
                         room-id user-id))

(defun nnmatrix-store-members (store room-id)
  "Return the known members of ROOM-ID in STORE, as (NAME . USER-ID) conses."
  (mapcar (lambda (row) (cons (car row) (cadr row)))
          (nnmatrix-store--select store "SELECT name, user FROM member WHERE room = ?" room-id)))

;;;; Messages

(defun nnmatrix-store--fts-text (string)
  "Return STRING for the index: ideographs and kana apart, each a word.
The index knows words by the blanks between them."
  (replace-regexp-in-string "[\u2e80-\u9fff\uac00-\ud7af\uf900-\ufaff\U00020000-\U0003ffff]" " \\& "
                            (or string "") t))

(defun nnmatrix-store--current-content (store eid content)
  "Return the content of the message EID of STORE, as last edited, and when.
That is (CONTENT . TS): CONTENT itself and nil if there is no edit."
  (pcase (nnmatrix-store--row
          store "SELECT x.content, x.ts FROM edit x JOIN event e ON e.eid = x.target
                 WHERE x.target = ? AND x.sender = e.sender AND x.encrypted >= e.encrypted
                   AND NOT EXISTS (SELECT 1 FROM redaction WHERE target = x.eid)
                 ORDER BY x.ts DESC LIMIT 1" eid)
    (`(,edited ,ts)
     (let ((new (nnmatrix-json-parse edited)))
       ;; An edit has no relation of its own: the original's holds.
       (when-let* ((relation (assq 'm.relates_to content)))
         (setq new (cons relation (assq-delete-all 'm.relates_to new))))
       (cons new ts)))
    (_ (cons content nil))))

(defun nnmatrix-store--refresh-text (store eid)
  "Work out anew the text of the message EID of STORE, for lists and searches."
  (pcase (nnmatrix-store--row
          store "SELECT id, room, sender, type, content FROM event
                 WHERE eid = ? AND conv IS NOT NULL" eid)
    (`(,id ,room-id ,sender ,type ,content)
     (let* ((name (nnmatrix-store-member-name store room-id sender))
            (text (nnmatrix-event-text
                   type (car (nnmatrix-store--current-content store eid (nnmatrix-json-parse content)))
                   name)))
       (nnmatrix-store--execute store "UPDATE event SET text = ? WHERE id = ?" text id)
       (nnmatrix-store--execute store "DELETE FROM event_fts WHERE rowid = ?" id)
       (nnmatrix-store--execute
        store "INSERT INTO event_fts (rowid, text, who, room) VALUES (?, ?, ?, ?)"
        id (nnmatrix-store--fts-text text)
        (nnmatrix-store--fts-text (concat name " " sender))
        (nnmatrix-store--fts-text (plist-get (nnmatrix-store-room store room-id) :name)))
       (nnmatrix-store--changed
        store (nnmatrix-store--value store "SELECT grp FROM article WHERE event = ?" id))))))

(defun nnmatrix-store--conversation (store room-id eid ord ts thread parent)
  "Return the conversation of a message of ROOM-ID in STORE: its first event's ID.
The message is EID, at ORD and time TS, in THREAD (or nil), a reply
to PARENT (or nil)."
  (or thread
      (and parent
           (nnmatrix-store--value store "SELECT conv FROM event WHERE eid = ? AND conv IS NOT NULL"
                                  parent))
      (let ((silence (* 1000 nnmatrix-conversation-silence)))
        (pcase (nnmatrix-store--row
                store "SELECT ts, conv FROM event WHERE room = ? AND ord < ?
                         AND conv IS NOT NULL AND thread IS NULL ORDER BY ord DESC LIMIT 1"
                room-id ord)
          ((and `(,last ,conversation) (guard (<= (abs (- ts last)) silence)))
           ;; A reply may have gone to an old conversation: go on with the
           ;; one the others were in.
           (or (nnmatrix-store--value
                store "SELECT conv FROM event WHERE room = ? AND ord < ? AND conv IS NOT NULL
                         AND thread IS NULL AND parent IS NULL AND ts >= ? ORDER BY ord DESC LIMIT 1"
                room-id ord (- ts silence))
               conversation))))
      eid))

(cl-defun nnmatrix-store--insert (store room-id event ord &key read older)
  "Put EVENT of ROOM-ID into STORE at ORD; return its ID if it is a message.
It is read if READ, and its number is from the older end if OLDER,
when its conversation is left to the caller."
  (let* ((eid (alist-get 'event_id event))
         (type (alist-get 'type event))
         (content (alist-get 'content event))
         (sender (alist-get 'sender event))
         (ts (or (alist-get 'origin_server_ts event) 0))
         (message-p (nnmatrix-event-message-p event))
         (thread (and message-p (nnmatrix-event-thread content)))
         (parent (and message-p (nnmatrix-event-parent content)))
         (target (nnmatrix-event-replaces event))
         (redacts (nnmatrix-event-redacts event))
         (encrypted (if (nnmatrix-event-encrypted-p event) 1 0))
         (own (equal sender (nnmatrix-store-user-id store))))
    (nnmatrix-store--execute
     store "INSERT INTO event (eid, room, ord, ts, sender, type, content, thread, parent, conv,
                               utd, encrypted, mention)
            VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
     eid room-id ord ts sender type (and message-p (nnmatrix-json-encode content)) thread parent
     (and message-p (if older eid
                      (nnmatrix-store--conversation store room-id eid ord ts thread parent)))
     (if (and message-p (nnmatrix-event-undecrypted-p event)) 1 0) encrypted
     (if (and message-p (not own)
              (nnmatrix-event-mentions-p content (nnmatrix-store-user-id store)))
         1 0))
    (cond
     (message-p
      (let* ((id (nnmatrix-store--value store "SELECT last_insert_rowid()"))
             (group (nnmatrix-store--value store "SELECT grp FROM room WHERE id = ?" room-id))
             (elsewhere (nnmatrix-store--value store "SELECT read_ord FROM room WHERE id = ?" room-id)))
        (nnmatrix-store--execute
         store "INSERT INTO article VALUES (?, ?, ?, ?)"
         group (nnmatrix-store--new-number store group older) id
         (if (or read own (and elsewhere (<= ord elsewhere))) 1 0))
        (nnmatrix-store--refresh-text store eid)
        (when (and own (not read) (not older))
          (nnmatrix-store--read-own store room-id ord thread))
        id))
     (target
      (nnmatrix-store--execute store "INSERT OR IGNORE INTO edit VALUES (?, ?, ?, ?, ?, ?)"
                               eid target sender ts
                               (nnmatrix-json-encode (alist-get 'm.new_content content)) encrypted)
      (nnmatrix-store--refresh-text store target)
      nil)
     (redacts
      (nnmatrix-store--execute
       store "INSERT OR IGNORE INTO redaction VALUES (?, ?, ?, ?)"
       redacts sender ts (nnmatrix-store--string (nnmatrix-get content 'reason)))
      ;; What it redacts may be an edit.
      (nnmatrix-store--refresh-text
       store (or (nnmatrix-store--value store "SELECT target FROM edit WHERE eid = ?" redacts)
                 redacts))
      nil)
     ((equal type "m.reaction")
      (let ((to (nnmatrix-get content 'm.relates_to 'event_id))
            (key (nnmatrix-get content 'm.relates_to 'key)))
        (when (and (stringp to) (stringp key))
          (nnmatrix-store--execute store "INSERT OR IGNORE INTO reaction VALUES (?, ?, ?, ?, ?)"
                                   eid to sender key ts)))
      nil)
     ((assq 'state_key event)
      (nnmatrix-store--apply-state store room-id event older)
      nil))))

(defun nnmatrix-store--sound (events)
  "Return EVENTS, a sequence, as a list without those that are no events.
Servers pass on what others send them."
  (cl-loop for event in (append events nil)
           when (and (consp event)
                     (stringp (alist-get 'event_id event)) (stringp (alist-get 'sender event))
                     (stringp (alist-get 'type event)) (integerp (alist-get 'origin_server_ts event))
                     (listp (alist-get 'content event)))
           collect event))

(defun nnmatrix-store--known-p (store eid)
  "Whether STORE has the event EID."
  (nnmatrix-store--value store "SELECT 1 FROM event WHERE eid = ?" eid))

(defun nnmatrix-store--repair (store event)
  "Give the message that EVENT, made by the proxy, is about its text in STORE.
It becomes unread, unless it was read on another device."
  (let* ((target (nnmatrix-event-repairs event))
         (content (or (nnmatrix-get event 'content 'm.new_content) (alist-get 'content event))))
    (pcase (nnmatrix-store--row store "SELECT id, room, ord, ts, sender, content FROM event
                                       WHERE eid = ? AND utd = 1" target)
      (`(,id ,room-id ,ord ,ts ,sender ,old)
       (let* ((reply (nnmatrix-get event 'content 'm.relates_to 'm.in_reply_to))
              (old-relation (assq 'm.relates_to (nnmatrix-json-parse old)))
              (content (cond ((assq 'm.relates_to content) content)
                             (old-relation (cons old-relation content))
                             (reply (cons `(m.relates_to (m.in_reply_to . ,reply)) content))
                             (t content)))
              (thread (nnmatrix-event-thread content)) (parent (nnmatrix-event-parent content)))
         ;; The placeholder did not say what the message belongs to.
         (when (or thread parent)
           (nnmatrix-store--execute
            store "UPDATE event SET thread = ?, parent = ?, conv = ? WHERE id = ?" thread parent
            (nnmatrix-store--conversation store room-id target ord ts thread parent) id))
         (nnmatrix-store--execute
          store "UPDATE event SET content = ?, utd = 0, mention = ? WHERE id = ?"
          (nnmatrix-json-encode content)
          (if (nnmatrix-event-mentions-p content (nnmatrix-store-user-id store)) 1 0) id)
         (let ((elsewhere (nnmatrix-store--value store "SELECT read_ord FROM room WHERE id = ?"
                                                 room-id)))
           (unless (or (equal sender (nnmatrix-store-user-id store))
                       (and elsewhere (<= ord elsewhere)))
             (nnmatrix-store--execute store "UPDATE article SET read = 0 WHERE event = ?" id)))
         (nnmatrix-store--refresh-text store target))))))

(defun nnmatrix-store--add-new (store room-id events &optional base)
  "Put EVENTS, oldest first, after those of ROOM-ID in STORE, from BASE on.
Those it has are left out."
  (let ((ord (or base (1+ (or (nnmatrix-store--value
                               store "SELECT MAX(ord) FROM event WHERE room = ?" room-id)
                              0)))))
    (dolist (event events)
      (cond ((nnmatrix-event-repairs event) (nnmatrix-store--repair store event))
            ((not (stringp (alist-get 'event_id event))))
            ((not (nnmatrix-store--known-p store (alist-get 'event_id event)))
             (nnmatrix-store--insert store room-id event ord)
             (cl-incf ord))))))

(defun nnmatrix-store--after-known (store events)
  "Return (KNOWN . REST) of EVENTS, oldest first.
REST are those after the last that STORE has; KNOWN is non-nil if
it has any."
  (let ((rest events) (known nil))
    (cl-loop for tail on events
             when (and (stringp (alist-get 'event_id (car tail)))
                       (not (nnmatrix-event-repairs (car tail)))
                       (nnmatrix-store--known-p store (alist-get 'event_id (car tail))))
             do (setq rest (cdr tail) known t))
    (cons known rest)))

;;;; Reading elsewhere

(defun nnmatrix-store--read-to (store room-id ord &optional thread)
  "Mark the messages of ROOM-ID in STORE up to ORD read, as read elsewhere.
THREAD limits that: to the messages outside threads if it is
\"main\", else to those of the thread it is the root of."
  (let* ((where (pcase thread
                  ('nil "")
                  ("main" " AND thread IS NULL")
                  (_ " AND thread = ?")))
         (count (apply #'nnmatrix-store--execute
                       store (concat "UPDATE article SET read = 1 WHERE read = 0 AND event IN
                                      (SELECT id FROM event WHERE room = ? AND ord <= ?" where ")")
                       room-id ord (and thread (not (equal thread "main")) (list thread)))))
    (unless (and thread (not (equal thread "main")))
      (nnmatrix-store--execute
       store "UPDATE room SET read_ord = ? WHERE id = ? AND COALESCE(read_ord, ?) <= ?"
       ord room-id ord ord))
    (when (and (integerp count) (> count 0))
      (nnmatrix-store--changed
       store (nnmatrix-store--value store "SELECT grp FROM room WHERE id = ?" room-id)))))

(defun nnmatrix-store--read-elsewhere (store room-id eid &optional ts thread)
  "Note that the user has read ROOM-ID in STORE up to the event EID.
If STORE lacks that, go by TS, the time it was read; THREAD is as
for `nnmatrix-store--read-to'.  Only a position further than the
last counts, so that what is marked unread in Gnus stays so."
  (pcase-let* ((`(,before ,receipt ,ack)
                (nnmatrix-store--row store "SELECT read_ord, receipt, ack FROM room WHERE id = ?"
                                     room-id))
               (known (nnmatrix-store--value
                       store "SELECT ord FROM event WHERE eid = ? AND room = ?" eid room-id))
               (ord (or known
                        (and ts (nnmatrix-store--value
                                 store "SELECT MAX(ord) FROM event WHERE room = ? AND ts <= ?"
                                 room-id ts)))))
    (unless thread
      ;; If that is still to be fetched, remember it.
      (nnmatrix-store--execute store "UPDATE room SET read_eid = ?, read_ts = ? WHERE id = ?"
                               (and (not known) eid) (and (not known) ts) room-id))
    (unless (or (null ord)
                ;; Our own receipt, come back.
                (member eid (list receipt ack)))
      (when (or thread (null before) (> ord before))
        (nnmatrix-store--read-to store room-id ord thread)))))

(defun nnmatrix-store--read-own (store room-id ord thread)
  "Note that the user, who has just written in ROOM-ID of STORE, has read it.
What came before ORD, the message's place: in THREAD, its root's ID,
or if that is nil outside threads, as a receipt for it would say.  If
nothing is unread in the room then, it is said so."
  (if thread
      (nnmatrix-store--read-to store room-id ord thread)
    (let ((before (nnmatrix-store--value store "SELECT read_ord FROM room WHERE id = ?" room-id)))
      (when (or (null before) (> ord before))
        (nnmatrix-store--read-to store room-id ord "main"))))
  (nnmatrix-store--acknowledge-room store room-id))

(defun nnmatrix-store--apply-receipts (store room-id events)
  "Apply the user's own receipts in EVENTS to ROOM-ID of STORE."
  (seq-doseq (event events)
    (pcase-dolist (`(,eid . ,types) (alist-get 'content event))
      (dolist (type '(m.read m.read.private))
        (when-let* ((users (alist-get type types))
                    (mine (alist-get (intern (nnmatrix-store-user-id store)) users)))
          (nnmatrix-store--read-elsewhere store room-id (symbol-name eid)
                                          (nnmatrix-get mine 'ts) (nnmatrix-get mine 'thread_id)))))))

;;;; Syncing

(defun nnmatrix-store--ingest-room (store room)
  "Put ROOM, a room of a sync response, into STORE.
Return `new' if STORE had no events of it, `stale' if some are
missing between what it has and these, which have to be fetched,
or nil."
  (pcase-let* (((map :id :membership :initial :name :dm :required-state :timeline :prev-batch
                     :limited :synthetic)
                room)
               (events (nnmatrix-store--sound timeline)))
    (cond
     (synthetic
      (dolist (event events)
        (when (nnmatrix-event-repairs event)
          (nnmatrix-store--repair store event)))
      nil)
     ((memq membership '(invite knock)) nil)
     (t
      (nnmatrix-store--ensure-room store id)
      (when (nnmatrix-store--string name)
        (nnmatrix-store--execute store "UPDATE room SET server_name = ? WHERE id = ?" name id))
      (when dm
        (nnmatrix-store--execute store "UPDATE room SET dm = ? WHERE id = ?" (if (eq dm t) 1 0) id))
      (when membership
        (nnmatrix-store--execute store "UPDATE room SET joined = ? WHERE id = ?"
                                 (if (memq membership '(leave ban)) 0 1) id))
      (seq-doseq (event required-state)
        (nnmatrix-store--apply-state store id event))
      (nnmatrix-store--assign-group store id)
      (let* ((had-p (nnmatrix-store--value store "SELECT 1 FROM event WHERE room = ? LIMIT 1" id))
             (stale-p (eql 1 (nnmatrix-store--value store "SELECT stale FROM room WHERE id = ?" id)))
             (status nil))
        (cond
         (stale-p
          ;; They will be fetched with the missing ones.
          (dolist (event events)
            (when (nnmatrix-event-repairs event)
              (nnmatrix-store--repair store event)))
          (setq status 'stale))
         ((null events))
         ((not had-p)
          ;; Told apart into read and unread at the end of the response.
          (let ((ord 0))
            (dolist (event events)
              (unless (or (nnmatrix-event-repairs event)
                          (nnmatrix-store--known-p store (alist-get 'event_id event)))
                (nnmatrix-store--insert store id event (cl-incf ord) :read t))))
          (nnmatrix-store--execute store "INSERT OR REPLACE INTO gap VALUES (?, 1, ?)" id prev-batch)
          (setq status 'new))
         (t
          (pcase-let ((`(,known . ,rest) (nnmatrix-store--after-known store events)))
            (if (or known (not (or limited initial)))
                (nnmatrix-store--add-new store id rest)
              (nnmatrix-store--execute store "UPDATE room SET stale = 1 WHERE id = ?" id)
              (setq status 'stale)))))
        status)))))

(defun nnmatrix-store--mark-first (store room-id count)
  "Say which of the messages of ROOM-ID, just met in STORE, are unread.
Those after the user's receipt, or if that is older, COUNT of them,
as many as the homeserver says.  Later only receipts count: some
homeservers count none any more after a receipt for any message."
  (let ((read (nnmatrix-store--value store "SELECT read_ord FROM room WHERE id = ?" room-id))
        (me (nnmatrix-store-user-id store)))
    (if read
        (nnmatrix-store--execute
         store "UPDATE article SET read = 0 WHERE event IN
                (SELECT id FROM event WHERE room = ? AND ord > ? AND conv IS NOT NULL AND sender <> ?)"
         room-id read me)
      (nnmatrix-store--execute
       store "UPDATE article SET read = 0 WHERE event IN
              (SELECT id FROM event WHERE room = ? AND conv IS NOT NULL AND sender <> ?
               ORDER BY ord DESC LIMIT ?)"
       room-id me count))))

(defun nnmatrix-store-ingest (store response)
  "Put RESPONSE, of a sync, into STORE, as one transaction.
It is a plist: :pos, :rooms, :account-data, :room-account-data and
:receipts, as from `nnmatrix-codec-decode-response'.  Return the IDs
of rooms with events missing (see `nnmatrix-store-fill')."
  (pcase-let (((map :pos :rooms :account-data :room-account-data :receipts) response)
              (new nil) (stale nil))
    (nnmatrix-store-transaction store
      (dolist (room rooms)
        (pcase (nnmatrix-store--ingest-room store room)
          ('new (push (plist-get room :id) new))
          ('stale (push (plist-get room :id) stale))))
      (seq-doseq (event account-data)
        (when (equal (alist-get 'type event) "m.direct")
          (let ((direct (cl-loop for (_ . ids) in (alist-get 'content event)
                                 when (vectorp ids) append (append ids nil))))
            (nnmatrix-store--execute store "UPDATE room SET direct = 0 WHERE direct = 1")
            (dolist (id direct)
              (when (stringp id)
                (nnmatrix-store--execute store "UPDATE room SET direct = 1 WHERE id = ?" id))))
          ;; For rooms met later.
          (nnmatrix-store-set-meta store "direct"
                                   (nnmatrix-json-encode (alist-get 'content event))))
        (when (equal (alist-get 'type event) "m.push_rules")
          (nnmatrix-store-set-push-rules store (alist-get 'content event))))
      (when new
        (nnmatrix-store--apply-direct store new))
      (pcase-dolist (`(,id . ,events) room-account-data)
        (seq-doseq (event events)
          (when-let* (((equal (alist-get 'type event) "m.fully_read"))
                      (eid (nnmatrix-get event 'content 'event_id)))
            (nnmatrix-store--read-elsewhere store id eid))))
      (pcase-dolist (`(,id . ,events) receipts)
        (nnmatrix-store--apply-receipts store id events))
      (dolist (room rooms)
        (when (member (plist-get room :id) new)
          (nnmatrix-store--mark-first
           store (plist-get room :id)
           (or (nnmatrix-get (plist-get room :counts) 'notification_count) 0))))
      (when pos
        (nnmatrix-store-set-meta store "pos" pos)))
    stale))

(defun nnmatrix-store--apply-direct (store room-ids)
  "Note which of ROOM-IDS, just met in STORE, are direct chats."
  (when-let* ((json (nnmatrix-store-meta store "direct")))
    (pcase-dolist (`(,_ . ,ids) (nnmatrix-json-parse json))
      (when (vectorp ids)
        (seq-doseq (id ids)
          (when (member id room-ids)
            (nnmatrix-store--execute store "UPDATE room SET direct = 1 WHERE id = ?" id)))))))

;;;; Missing and older events

(defun nnmatrix-store-stale-rooms (store)
  "Return the IDs of the rooms of STORE whose newest events are to be fetched."
  (mapcar #'car (nnmatrix-store--select store "SELECT id FROM room WHERE stale = 1 AND joined = 1")))

(defun nnmatrix-store-reaches-p (store events)
  "Whether STORE has any of EVENTS."
  (cl-some (lambda (event) (nnmatrix-store--known-p store (alist-get 'event_id event))) events))

(defun nnmatrix-store--add-members (store room-id state)
  "Take the names of ROOM-ID's members that STORE lacks from STATE, old events."
  (dolist (event state)
    (when (equal (alist-get 'type event) "m.room.member")
      (nnmatrix-store--apply-state store room-id event t))))

(defun nnmatrix-store-fill (store room-id events token &optional state again)
  "Put EVENTS, the newest of ROOM-ID, oldest first, into STORE.
TOKEN fetches those before them, or is nil if there are none.  If
EVENTS do not reach back to what STORE has, a gap is noted.  STATE
has their senders' names.  If AGAIN, there are newer ones by now,
still to be fetched."
  (nnmatrix-store-transaction store
    (nnmatrix-store--add-members store room-id state)
    (pcase-let ((`(,known . ,rest) (nnmatrix-store--after-known store (nnmatrix-store--sound events)))
                (last (or (nnmatrix-store--value
                           store "SELECT MAX(ord) FROM event WHERE room = ?" room-id)
                          0)))
      (if (or known (null token))
          (nnmatrix-store--add-new store room-id rest (1+ last))
        (let ((base (+ last nnmatrix-store--gap-width)))
          (nnmatrix-store--add-new store room-id rest base)
          (nnmatrix-store--execute store "INSERT OR REPLACE INTO gap VALUES (?, ?, ?)"
                                   room-id base token)))
      (nnmatrix-store--execute store "UPDATE room SET stale = ? WHERE id = ?" (if again 1 0) room-id)
      ;; One of them may be what a receipt was for.
      (pcase (nnmatrix-store--row store "SELECT read_eid, read_ts FROM room WHERE id = ?" room-id)
        (`(,(and eid (pred stringp)) ,ts)
         (nnmatrix-store--read-elsewhere store room-id eid ts))))))

(defun nnmatrix-store-gap (store room-id &optional eid)
  "Return the gap of ROOM-ID in STORE before the event EID (or its newest one).
That is (ORD TOKEN FIRST): its place, the token to fetch the events
before it with (nil if unknown), and the ID of the first event after
it.  Return nil if nothing is missing before EID."
  (nnmatrix-store--row
   store "SELECT g.ord, g.token, (SELECT eid FROM event WHERE room = g.room AND ord >= g.ord
                                  ORDER BY ord LIMIT 1)
          FROM gap g WHERE g.room = ? AND g.ord <= COALESCE((SELECT ord FROM event WHERE eid = ?), g.ord)
          ORDER BY g.ord DESC LIMIT 1" room-id eid))

(defun nnmatrix-store-gap-before-p (store eid)
  "Whether events are missing between EID and those of its room before it in STORE.
Not if it is the first that STORE has."
  (nnmatrix-store--value
   store "SELECT 1 FROM event e JOIN gap g ON g.room = e.room
          WHERE e.eid = ? AND e.ord >= g.ord
            AND EXISTS (SELECT 1 FROM event WHERE room = e.room AND ord < g.ord)
            AND NOT EXISTS (SELECT 1 FROM event WHERE room = e.room AND ord >= g.ord AND ord < e.ord
                            AND conv IS NOT NULL)" eid))

(defun nnmatrix-store-add-older (store room-id gap events token &optional state)
  "Put EVENTS, oldest first, into STORE before GAP, a place of ROOM-ID.
TOKEN fetches those before them, or is nil if there are none; STATE
has their senders' names.  Return the number of messages among
them; they are read."
  (nnmatrix-store-transaction store
    (nnmatrix-store--add-members store room-id state)
    (pcase-let* ((`(,known . ,rest) (nnmatrix-store--after-known store (nnmatrix-store--sound events)))
                 (ord gap) (messages 0))
      (dolist (event (reverse rest))
        (when (and (stringp (alist-get 'event_id event))
                   (not (nnmatrix-event-repairs event)))
          (when (nnmatrix-store--insert store room-id event (cl-decf ord) :read t :older t)
            (cl-incf messages))))
      (nnmatrix-store--execute store "DELETE FROM gap WHERE room = ? AND ord = ?" room-id gap)
      (when (and token (not known))
        (nnmatrix-store--execute store "INSERT OR REPLACE INTO gap VALUES (?, ?, ?)"
                                 room-id ord token))
      (nnmatrix-store--join-conversations store room-id ord gap)
      messages)))

(defun nnmatrix-store--join-conversations (store room-id from to)
  "Tell apart the conversations of ROOM-ID in STORE from place FROM to TO.
The one that began at TO may have begun before."
  (pcase-dolist (`(,eid ,ord ,ts ,thread ,parent)
                 (nnmatrix-store--select
                  store "SELECT eid, ord, ts, thread, parent FROM event
                         WHERE room = ? AND ord >= ? AND ord < ? AND conv IS NOT NULL ORDER BY ord"
                  room-id from to))
    (nnmatrix-store--execute
     store "UPDATE event SET conv = ? WHERE eid = ?"
     (nnmatrix-store--conversation store room-id eid ord ts thread parent) eid))
  (pcase (nnmatrix-store--row
          store "SELECT eid, ord, ts FROM event WHERE room = ? AND ord >= ? AND conv = eid
                   AND thread IS NULL AND parent IS NULL ORDER BY ord LIMIT 1" room-id to)
    (`(,eid ,ord ,ts)
     (let ((conversation (nnmatrix-store--conversation store room-id eid ord ts nil nil)))
       (unless (equal conversation eid)
         (nnmatrix-store--execute
          store "UPDATE event SET conv = ? WHERE conv = ? AND thread IS NULL" conversation eid))))))

;;;; What Gnus asks

(defun nnmatrix-store-unread (store group)
  "Return the numbers of the unread articles of GROUP in STORE, sorted."
  (mapcar #'car (nnmatrix-store--select
                 store "SELECT num FROM article WHERE grp = ? AND read = 0 ORDER BY num" group)))

(defun nnmatrix-store-mark (store group low high read)
  "Mark the articles LOW to HIGH of GROUP in STORE read if READ, else unread."
  (nnmatrix-store--execute store "UPDATE article SET read = ? WHERE grp = ? AND num BETWEEN ? AND ?"
                           (if read 1 0) group low high))

(defun nnmatrix-store-number (store eid)
  "Return (GROUP . NUMBER) of the message EID of STORE, or nil."
  (pcase (nnmatrix-store--row
          store "SELECT a.grp, a.num FROM article a JOIN event e ON e.id = a.event WHERE e.eid = ?" eid)
    (`(,group ,number) (cons group number))))

(defun nnmatrix-store-event-id (store group number)
  "Return the event ID of the article NUMBER of GROUP in STORE, or nil."
  (nnmatrix-store--value
   store "SELECT e.eid FROM article a JOIN event e ON e.id = a.event WHERE a.grp = ? AND a.num = ?"
   group number))

(defun nnmatrix-store-room-of (store eid)
  "Return the ID of the room of the event EID of STORE, or nil."
  (nnmatrix-store--value store "SELECT room FROM event WHERE eid = ?" eid))

(defun nnmatrix-store-latest (store room-id &optional message-p)
  "Return the ID of the latest event of ROOM-ID in STORE, or message if MESSAGE-P."
  (nnmatrix-store--value
   store (concat "SELECT eid FROM event WHERE room = ?" (and message-p " AND conv IS NOT NULL")
                 " ORDER BY ord DESC LIMIT 1")
   room-id))

(defun nnmatrix-store-latest-in-thread (store thread)
  "Return the ID of the latest message in THREAD in STORE, or of its root."
  (or (nnmatrix-store--value
       store "SELECT eid FROM event WHERE thread = ? ORDER BY ord DESC LIMIT 1" thread)
      thread))

(defconst nnmatrix-store--overview
  (concat "SELECT a.num, e.eid, e.ts, e.sender, m.name, e.type, e.text, e.thread, e.parent, e.conv,
                  (SELECT conv FROM event WHERE eid = e.thread), e.utd, e.encrypted, e.mention,
                  e.room, " nnmatrix-store--room-name ", r.direct OR r.dm OR g.room IS NOT NULL,
                  (SELECT ts FROM redaction WHERE target = e.eid), LENGTH(e.content), e.content
           FROM article a JOIN event e ON e.id = a.event JOIN room r ON r.id = e.room
                JOIN grp g ON g.name = a.grp
                LEFT JOIN member m ON m.room = e.room AND m.user = e.sender ")
  "SQL for `nnmatrix-store-overview's.")

(cl-defstruct (nnmatrix-message
               (:constructor nnmatrix-store--make-message
                             (number event-id ts sender name type text thread parent conversation
                                     thread-conversation undecrypted encrypted mention
                                     room-id room alone redacted size content)))
  "A message as `nnmatrix-store--overview' gives it."
  number event-id ts sender name type text thread parent conversation thread-conversation
  undecrypted encrypted mention room-id room alone redacted size content)

(defun nnmatrix-store--messages (store where &rest values)
  "Return the messages of STORE that WHERE, the rest of a query, with VALUES finds."
  (mapcar (lambda (row) (apply #'nnmatrix-store--make-message row))
          (apply #'nnmatrix-store--select store (concat nnmatrix-store--overview where) values)))

(defun nnmatrix-store-messages (store group low high)
  "Return the `nnmatrix-message's of GROUP in STORE numbered LOW to HIGH."
  (nnmatrix-store--messages store "WHERE a.grp = ? AND a.num BETWEEN ? AND ? ORDER BY a.num"
                            group low high))

(defun nnmatrix-store-latest-messages (store room-id count)
  "Return the last COUNT `nnmatrix-message's of ROOM-ID in STORE, in order."
  (nreverse (nnmatrix-store--messages store "WHERE e.room = ? ORDER BY e.ord DESC LIMIT ?"
                                      room-id count)))

(defun nnmatrix-store-message (store eid)
  "Return the `nnmatrix-message' of the event EID in STORE, or nil."
  (car (nnmatrix-store--messages store "WHERE e.eid = ?" eid)))

(defun nnmatrix-store-conversation-messages (store eid)
  "Return the `nnmatrix-message's of the conversation of EID in STORE.
With them those of its threads."
  (let ((conversation (nnmatrix-store--value
                       store "SELECT COALESCE((SELECT conv FROM event WHERE eid = e.thread), conv)
                              FROM event e WHERE eid = ?" eid)))
    (nnmatrix-store--messages
     store "WHERE e.conv = ?1 OR e.eid = ?1
              OR e.conv IN (SELECT eid FROM event WHERE conv = ?1) ORDER BY a.num"
     conversation)))

(defun nnmatrix-store-edited (store message)
  "Return (CONTENT . TS) of MESSAGE of STORE as last edited; TS is nil if never."
  (nnmatrix-store--current-content store (nnmatrix-message-event-id message)
                                   (nnmatrix-json-parse (nnmatrix-message-content message))))

(defun nnmatrix-store-reactions (store eid)
  "Return the reactions to the event EID of STORE, as (KEY NAME ...) lists."
  (let ((reactions nil))
    (pcase-dolist (`(,key ,name)
                   (nnmatrix-store--select
                    store "SELECT x.key, COALESCE(m.name, x.sender) FROM reaction x
                             LEFT JOIN event e ON e.eid = x.target
                             LEFT JOIN member m ON m.room = e.room AND m.user = x.sender
                           WHERE x.target = ? AND NOT EXISTS
                             (SELECT 1 FROM redaction WHERE target = x.eid) ORDER BY x.ts" eid))
      (if-let* ((entry (assoc key reactions)))
          (nconc entry (list name))
        (setq reactions (nconc reactions (list (list key name))))))
    reactions))

(defun nnmatrix-store-redaction (store eid)
  "Return (NAME TS REASON) of the redaction of the event EID of STORE, or nil."
  (nnmatrix-store--row
   store "SELECT COALESCE(m.name, x.sender), x.ts, x.reason FROM redaction x
            LEFT JOIN event e ON e.eid = x.target
            LEFT JOIN member m ON m.room = e.room AND m.user = x.sender
          WHERE x.target = ?" eid))

(defun nnmatrix-store-search (store query &optional groups)
  "Return the articles of STORE that QUERY, in FTS5's syntax, finds.
As (GROUP NUMBER RANK) lists, in GROUPS only if non-nil; the lower
its rank, the better an article matches."
  (let ((rows (nnmatrix-store--select
               store "SELECT a.grp, a.num, f.rank FROM event_fts f JOIN article a ON a.event = f.rowid
                      WHERE event_fts MATCH ? ORDER BY a.grp, a.num" query)))
    (if groups
        (cl-remove-if-not (lambda (row) (member (car row) groups)) rows)
      rows)))

;;;; Messages not decrypted

(defun nnmatrix-store-undecrypted (store)
  "Return the latest messages of STORE not decrypted, as (ROOM-ID . EVENT-ID)s."
  (mapcar (lambda (row) (cons (car row) (cadr row)))
          (nnmatrix-store--select store "SELECT e.room, e.eid FROM event e JOIN room r ON r.id = e.room
                                         WHERE e.utd = 1 AND r.joined = 1 ORDER BY e.ts DESC LIMIT 200")))

(defun nnmatrix-store-decrypted (store event)
  "Give a message of STORE the text it has in EVENT, the same one, decrypted."
  (let ((type (alist-get 'type event)) (event-id (alist-get 'event_id event)))
    (nnmatrix-store-transaction store
      (nnmatrix-store--repair
       store `((content . ,(if (member type nnmatrix-event-message-types) (alist-get 'content event)
                             `((msgtype . "m.notice") (body . ,(format "[%s]" type)))))
               (unsigned (,nnmatrix-event-marker (repairs . ,event-id)))))
      (when (member type nnmatrix-event-message-types)
        (nnmatrix-store--execute store "UPDATE event SET type = ? WHERE eid = ?" type event-id)
        (nnmatrix-store--refresh-text store event-id)))))

;;;; Receipts to send

(defun nnmatrix-store-acknowledge (store group low high)
  "Note the rooms of GROUP in STORE that have become read as having to be said so.
Those with an article numbered from LOW to HIGH, and nothing unread."
  (pcase-dolist (`(,room-id)
                 (nnmatrix-store--select
                  store "SELECT DISTINCT e.room FROM article a JOIN event e ON e.id = a.event
                         WHERE a.grp = ? AND a.num BETWEEN ? AND ?" group low high))
    (nnmatrix-store--acknowledge-room store room-id)))

(defun nnmatrix-store--acknowledge-room (store room-id)
  "Note ROOM-ID of STORE as having to be said read, if nothing in it is unread."
  (unless (nnmatrix-store--value
           store "SELECT 1 FROM article a JOIN event e ON e.id = a.event
                  WHERE e.room = ? AND a.read = 0 LIMIT 1" room-id)
    (let ((latest (nnmatrix-store-latest store room-id)))
      (nnmatrix-store--execute
       store "UPDATE room SET ack = ? WHERE id = ? AND COALESCE(receipt, '') <> ?"
       latest room-id latest))))

(defun nnmatrix-store-receipts (store)
  "Return the receipts STORE has to send, as (ROOM-ID . EVENT-ID) conses."
  (mapcar (lambda (row) (cons (car row) (cadr row)))
          (nnmatrix-store--select store "SELECT id, ack FROM room WHERE ack IS NOT NULL AND joined = 1")))

(defun nnmatrix-store-receipt-sent (store room-id eid)
  "Note in STORE that a receipt for EID in ROOM-ID has been sent."
  (nnmatrix-store--execute store "UPDATE room SET receipt = ? WHERE id = ?" eid room-id)
  (nnmatrix-store--execute store "UPDATE room SET ack = NULL WHERE id = ? AND ack = ?" room-id eid))

;;;; Push rules

(defun nnmatrix-store-push-rules (store)
  "Return the user's push rules in STORE, the global ones, or nil if it has none.
An alist of their kinds to vectors of rules, as in an m.push_rules
event; see `nnmatrix-push'."
  (let ((cache (or (nnmatrix-store-push-cache store)
                   (setf (nnmatrix-store-push-cache store)
                         (or (when-let* ((json (nnmatrix-store-meta store "push_rules")))
                               (ignore-errors (nnmatrix-json-parse json)))
                             'none)))))
    (and (consp cache) cache)))

(defun nnmatrix-store-set-push-rules (store content)
  "Keep the push rules of CONTENT, an m.push_rules event's, in STORE.
Or the answer to a request for /pushrules/.  Return non-nil if they
have changed: then so has every group, as what notifies has."
  (when-let* ((global (nnmatrix-get content 'global))
              ((consp global))
              (json (nnmatrix-json-encode global))
              ((not (equal json (nnmatrix-store-meta store "push_rules")))))
    (nnmatrix-store-set-meta store "push_rules" json)
    (setf (nnmatrix-store-push-cache store) global)
    (dolist (group (nnmatrix-store-groups store))
      (nnmatrix-store--changed store (car group)))
    t))

(provide 'nnmatrix-store)

;;; nnmatrix-store.el ends here
