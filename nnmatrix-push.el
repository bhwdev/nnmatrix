;;; nnmatrix-push.el --- When rooms notify: the user's push rules  -*- lexical-binding: t; -*-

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

;; Which messages notify the user is said by their push rules, kept in
;; their account, which every client reads and sets.  The homeserver
;; tries them in order, and the first that applies to a message says
;; whether it notifies.
;;
;; Element offers four levels of a room's notifications, each made of a
;; rule: as by default (no rule); all messages (a room rule that
;; notifies); mentions and keywords (one that does not, which the rules
;; for mentions and keywords come before); and never (an override rule,
;; which comes before them).  `nnmatrix-push-room-notifications' tells
;; them as Element does, and `nnmatrix-room-notifications' sets them as
;; Element does.  `nnmatrix-push-message-notifies-p' applies the rules to
;; a stored message, as the homeserver would; for other programs, such as
;; one that shows only what calls for attention.
;;
;; The store keeps the rules from the account data of each sync, and from
;; a request for them once a connection (see `nnmatrix-sync').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(require 'nnmatrix-api)
(require 'nnmatrix-store)
(require 'nnmatrix-sync)

(declare-function nnmatrix-read-room "nnmatrix-post")
(declare-function nnmatrix--summary-message "nnmatrix")

(defconst nnmatrix-push-levels
  '((default . "Match default setting")
    (all . "All messages")
    (mentions . "Mentions and keywords")
    (mute . "Mute"))
  "The levels of a room's notifications, as Element names them.")

(defconst nnmatrix-push--kinds '(override content room sender underride)
  "The kinds of push rules, in the order they are tried.")

(defconst nnmatrix-push--legacy-mentions
  '(".m.rule.contains_display_name" ".m.rule.contains_user_name" ".m.rule.roomnotif")
  "Rules that do not apply to a message that says whom it mentions (MSC3952).")

;;;; Applying rules

(defun nnmatrix-push--path (key)
  "Return KEY, a dotted path to a property of an event, as a list of symbols.
A dot or backslash in a name is escaped by a backslash."
  (let ((names nil) (name nil) (escaped nil))
    (dolist (char (string-to-list key))
      (cond (escaped (push char name) (setq escaped nil))
            ((eq char ?\\) (setq escaped t))
            ((eq char ?.) (push (apply #'string (nreverse name)) names) (setq name nil))
            (t (push char name))))
    (mapcar #'intern (nreverse (cons (apply #'string (nreverse name)) names)))))

(defun nnmatrix-push--value (event key)
  "Return the value at KEY, a dotted path, in EVENT, or `absent' if there is none.
As JSON has it: null is `:null'."
  (catch 'absent
    (let ((value event))
      (dolist (name (nnmatrix-push--path key) value)
        (let ((cell (and (consp value) (assq name value))))
          (unless cell
            (throw 'absent 'absent))
          (setq value (cdr cell)))))))

(defun nnmatrix-push--glob (pattern)
  "Return a regexp that matches what the glob PATTERN does: * and ? are wild."
  (mapconcat (lambda (char)
               (pcase char
                 (?* "[^z-a]*")
                 (?? "[^z-a]")
                 (_ (regexp-quote (string char)))))
             pattern ""))

(defun nnmatrix-push--matches-p (regexp value word)
  "Whether REGEXP matches all of VALUE, a string, ignoring case.
If WORD, a part of it between word boundaries: as the spec has it for
the body, the beginning or end, or a character not an ASCII letter,
digit or underscore."
  (and (stringp value)
       (let ((case-fold-search t))
         (string-match-p (if word
                             (concat "\\(?:\\`\\|[^A-Za-z0-9_]\\)\\(?:" regexp
                                     "\\)\\(?:[^A-Za-z0-9_]\\|\\'\\)")
                           (concat "\\`\\(?:" regexp "\\)\\'"))
                         value))))

(defun nnmatrix-push--condition-p (condition event context)
  "Whether CONDITION, of a push rule, holds for EVENT.
CONTEXT is a plist of :display-name, the user's in the room or nil,
and :members, a function that returns how many members it has.  The
power to notify the whole room is not stored: every sender is taken
to have it.  An unknown condition never holds."
  (let ((kind (alist-get 'kind condition))
        (key (alist-get 'key condition)))
    (pcase kind
      ("event_match"
       (let ((pattern (alist-get 'pattern condition)))
         (and (stringp key) (stringp pattern)
              (nnmatrix-push--matches-p (nnmatrix-push--glob pattern)
                                        (nnmatrix-push--value event key)
                                        (equal key "content.body")))))
      ("event_property_is"
       (and (stringp key) (assq 'value condition)
            (equal (nnmatrix-push--value event key) (alist-get 'value condition))))
      ("event_property_contains"
       (let ((values (and (stringp key) (nnmatrix-push--value event key))))
         (and (vectorp values) (assq 'value condition)
              (seq-contains-p values (alist-get 'value condition)) t)))
      ("contains_display_name"
       (let ((name (plist-get context :display-name)))
         (and (stringp name) (not (string-blank-p name))
              (nnmatrix-push--matches-p (regexp-quote name)
                                        (nnmatrix-push--value event "content.body") t))))
      ("room_member_count"
       (let ((is (alist-get 'is condition)))
         (and (stringp is)
              (string-match (rx bos (group (? (or "==" "<=" ">=" "<" ">"))) (group (+ digit)) eos) is)
              (let ((members (funcall (plist-get context :members)))
                    (bound (string-to-number (match-string 2 is))))
                (and members
                     (funcall (pcase (match-string 1 is)
                                ((or "" "==") #'=) ("<" #'<) (">" #'>) ("<=" #'<=) (">=" #'>=))
                              members bound))))))
      ("sender_notification_permission" t))))

(defun nnmatrix-push--applies-p (kind rule event context)
  "Whether RULE, of KIND, applies to EVENT.  CONTEXT is as for the conditions."
  (and (eq t (alist-get 'enabled rule))
       (not (and (assq 'm.mentions (alist-get 'content event))
                 (member (alist-get 'rule_id rule) nnmatrix-push--legacy-mentions)))
       (pcase kind
         ('content
          (let ((pattern (alist-get 'pattern rule)))
            (and (stringp pattern)
                 (nnmatrix-push--matches-p (nnmatrix-push--glob pattern)
                                           (nnmatrix-push--value event "content.body") t))))
         ('room (equal (alist-get 'rule_id rule) (alist-get 'room_id event)))
         ('sender (equal (alist-get 'rule_id rule) (alist-get 'sender event)))
         (_ (seq-every-p (lambda (condition) (nnmatrix-push--condition-p condition event context))
                         (or (alist-get 'conditions rule) []))))))

(defun nnmatrix-push-actions (rules event context)
  "Return the actions of the first of RULES that applies to EVENT, as a list.
Nil if none does.  RULES are as `nnmatrix-store-push-rules' returns
them, CONTEXT as `nnmatrix-push--condition-p' takes it."
  (catch 'found
    (dolist (kind nnmatrix-push--kinds)
      (seq-doseq (rule (alist-get kind rules))
        (when (nnmatrix-push--applies-p kind rule event context)
          (throw 'found (append (alist-get 'actions rule) nil)))))
    nil))

(defun nnmatrix-push--notify-p (actions)
  "Whether ACTIONS of a push rule notify."
  (and (seq-some (lambda (action) (member action '("notify" "coalesce"))) actions) t))

;;;; Rooms

(defun nnmatrix-push--silent-p (actions)
  "Whether ACTIONS of a push rule are those of one that silences."
  (or (seq-empty-p actions) (equal (append actions nil) '("dont_notify"))))

(defun nnmatrix-push--mute-rule-p (rule room-id)
  "Whether RULE, an override rule, is one that mutes ROOM-ID, as Element makes it."
  (let ((conditions (alist-get 'conditions rule)))
    (and (eq t (alist-get 'enabled rule))
         (nnmatrix-push--silent-p (alist-get 'actions rule))
         (vectorp conditions) (= (length conditions) 1)
         (let ((condition (aref conditions 0)))
           (and (equal (alist-get 'kind condition) "event_match")
                (equal (alist-get 'key condition) "room_id")
                (equal (alist-get 'pattern condition) room-id))))))

(defun nnmatrix-push--room-rule (rules room-id)
  "Return the room rule of ROOM-ID among RULES, or nil."
  (seq-find (lambda (rule) (equal (alist-get 'rule_id rule) room-id)) (alist-get 'room rules)))

(defun nnmatrix-push-room-level (rules room-id)
  "Return how ROOM-ID notifies by RULES: a key of `nnmatrix-push-levels'.
As Element tells it; a room rule that notifies, loudly or not, is
`all'."
  (cond ((seq-some (lambda (rule) (nnmatrix-push--mute-rule-p rule room-id))
                   (alist-get 'override rules))
         'mute)
        ((when-let* ((rule (nnmatrix-push--room-rule rules room-id))
                     ((eq t (alist-get 'enabled rule))))
           (if (nnmatrix-push--silent-p (alist-get 'actions rule)) 'mentions 'all)))
        (t 'default)))

(defun nnmatrix-push-room-notifications (store room-id)
  "Return how ROOM-ID of STORE notifies: a key of `nnmatrix-push-levels'."
  (nnmatrix-push-room-level (nnmatrix-store-push-rules store) room-id))

;;;; Messages

(defun nnmatrix-push--event (message)
  "Return MESSAGE, an `nnmatrix-message', as the event push rules apply to."
  `((event_id . ,(nnmatrix-message-event-id message))
    (type . ,(nnmatrix-message-type message))
    (sender . ,(nnmatrix-message-sender message))
    (room_id . ,(nnmatrix-message-room-id message))
    (content . ,(when-let* ((json (nnmatrix-message-content message)))
                  (ignore-errors (nnmatrix-json-parse json))))))

(defun nnmatrix-push-message-notifies-p (store message)
  "Whether MESSAGE, of STORE, notifies the user by their push rules.
Nil if STORE has no rules."
  (let ((room-id (nnmatrix-message-room-id message)))
    (nnmatrix-push--notify-p
     (nnmatrix-push-actions
      (nnmatrix-store-push-rules store) (nnmatrix-push--event message)
      (list :display-name (nnmatrix-store-member-name store room-id (nnmatrix-store-user-id store))
            :members (lambda () (length (nnmatrix-store-members store room-id))))))))

(defun nnmatrix-push-quiet-p (store message)
  "Whether MESSAGE, of STORE, is from a room that would not call for it.
One set to notify of mentions and keywords only, or muted, where
MESSAGE does not notify."
  (and (memq (nnmatrix-push-room-notifications store (nnmatrix-message-room-id message))
             '(mentions mute))
       (not (nnmatrix-push-message-notifies-p store message))))

;;;; Setting a room's level

(defun nnmatrix-push--endpoint (kind rule-id)
  "Return the endpoint of the global push rule RULE-ID of KIND, a string."
  (format "pushrules/global/%s/%s" kind (url-hexify-string rule-id)))

(defun nnmatrix-push--delete (session kind rule-id)
  "Delete the push rule RULE-ID of KIND of SESSION's user; it may be gone already."
  (condition-case err
      (nnmatrix-api-wait session (nnmatrix-push--endpoint kind rule-id) :method 'delete)
    (nnmatrix-error
     (unless (eql 404 (nnmatrix-error-status (nth 2 err)))
       (signal (car err) (cdr err))))))

(defun nnmatrix-push-set-room-notifications (session room-id level)
  "Have ROOM-ID notify SESSION's user as LEVEL, a key of `nnmatrix-push-levels', says.
With the rules Element makes, and waiting for the homeserver; signal
an `nnmatrix-error' if it fails.  The store then has the new rules."
  (unless (assq level nnmatrix-push-levels)
    (error "Nnmatrix: No such level of notifications: %S" level))
  (let* ((store (nnmatrix-session-store session))
         (rules (nnmatrix-store-push-rules store)))
    (cl-flet ((put-rule (kind data)
                (nnmatrix-api-wait session (nnmatrix-push--endpoint kind room-id)
                  :method 'put :data data)))
      ;; A room is muted by an override rule of any name.
      (unless (eq level 'mute)
        (seq-doseq (rule (alist-get 'override rules))
          (when (nnmatrix-push--mute-rule-p rule room-id)
            (nnmatrix-push--delete session "override" (alist-get 'rule_id rule)))))
      (when (and (memq level '(default mute)) (nnmatrix-push--room-rule rules room-id))
        (nnmatrix-push--delete session "room" room-id))
      (pcase level
        ('mute (put-rule "override" `((conditions . [((kind . "event_match") (key . "room_id")
                                                      (pattern . ,room-id))])
                                      (actions . []))))
        ('mentions (put-rule "room" '((actions . []))))
        ('all (put-rule "room" '((actions . ["notify" ((set_tweak . "sound") (value . "default"))])))))))
  (when (nnmatrix-store-set-push-rules (nnmatrix-session-store session)
                                       (nnmatrix-api-wait session "pushrules/"))
    (nnmatrix-sync--changed session)))

(defun nnmatrix-push--read-level (store room)
  "Ask how ROOM, a plist, of STORE is to notify; return a key of `nnmatrix-push-levels'."
  (let* ((now (alist-get (nnmatrix-push-room-notifications store (plist-get room :id))
                         nnmatrix-push-levels))
         (choices (mapcar (pcase-lambda (`(,level . ,name)) (cons name level)) nnmatrix-push-levels)))
    (cdr (assoc (completing-read (format-prompt "Notifications of %s" now (plist-get room :name))
                                 (lambda (string predicate action)
                                   (if (eq action 'metadata)
                                       '(metadata (display-sort-function . identity))
                                     (complete-with-action action choices string predicate)))
                                 nil t nil nil now)
                choices))))

;;;###autoload
(defun nnmatrix-room-notifications (&optional session room level)
  "Set when ROOM, a plist, of SESSION notifies: as LEVEL says.
As in Element's room settings: as by default, for all messages, for
mentions and keywords only, or never.  Interactively, or if they are
nil, ask for the room and the level."
  (interactive)
  (require 'nnmatrix)
  (unless room
    (pcase-setq `(,session . ,room) (nnmatrix-read-room "Notifications of")))
  (let ((level (or level (nnmatrix-push--read-level (nnmatrix-session-store session) room))))
    (condition-case err
        (nnmatrix-push-set-room-notifications session (plist-get room :id) level)
      (nnmatrix-error (user-error "Nnmatrix: %s" (cadr err))))
    (message "Nnmatrix: %s: %s" (plist-get room :name) (alist-get level nnmatrix-push-levels))))

(defun nnmatrix-summary-notifications ()
  "Set when the room of the message at point notifies, as Element's room settings do."
  (interactive)
  (pcase-let* ((`(,session . ,message) (save-current-buffer (nnmatrix--summary-message)))
               (store (nnmatrix-session-store session)))
    (nnmatrix-room-notifications session (nnmatrix-store-room store (nnmatrix-message-room-id message)))))

(provide 'nnmatrix-push)

;;; nnmatrix-push.el ends here
