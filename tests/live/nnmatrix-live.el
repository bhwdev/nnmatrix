;;; nnmatrix-live.el --- End-to-end test against a real homeserver  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run by scripts/live-test, which starts the homeserver and says where it
;; is in the environment.  Alice reads and writes in Gnus; Bob writes
;; through nnmatrix's own functions, encrypted too; Alice's phone is a
;; second device of hers that talks to the homeserver directly.

;;; Code:

(require 'nnmatrix)
(require 'nnmatrix-test-lib)

(defvar nnmatrix-live--homeserver (getenv "NNMATRIX_LIVE_HOMESERVER"))
(defvar nnmatrix-live--limit 1)
(defvar nnmatrix-live--phone nil "The access token of Alice's phone.")

(defun nnmatrix-live--say (format-string &rest args)
  "Print FORMAT-STRING with ARGS."
  (princ (concat (apply #'format format-string args) "\n")))

(defun nnmatrix-live--wait (what predicate &optional seconds)
  "Wait for PREDICATE to return non-nil, at most SECONDS (30), and return that.
WHAT is what it is about."
  (let ((deadline (+ (float-time) (or seconds 30))) value)
    (while (not (setq value (funcall predicate)))
      (when (> (float-time) deadline)
        (error "Timed out waiting: %s" what))
      (accept-process-output nil 0.1))
    (nnmatrix-live--say "ok   %s" what)
    value))

(defun nnmatrix-live--check (what value)
  "Signal an error unless VALUE is non-nil, WHAT it is about."
  (unless value (error "Not so: %s" what))
  (nnmatrix-live--say "ok   %s" what)
  value)

(defun nnmatrix-live--login (user)
  "Log USER in; return the session once it has synced."
  (let ((id (format "@%s:localhost" user)))
    (nnmatrix-login id (concat user "pw") nnmatrix-live--homeserver)
    (let ((session (nnmatrix-session id)))
      (nnmatrix-live--wait (format "%s has logged in and synced" user)
                           (lambda () (nnmatrix-session-has-synced-p session)))
      session)))

(defun nnmatrix-live--phone (method endpoint &optional data)
  "Make a METHOD request to ENDPOINT with DATA as Alice's phone."
  (plz method (concat nnmatrix-live--homeserver "/_matrix/client/v3/" endpoint)
    :headers `(("Content-Type" . "application/json")
               ,@(and nnmatrix-live--phone `(("Authorization" . ,(concat "Bearer " nnmatrix-live--phone)))))
    :body (unless (eq method 'get) (nnmatrix-json-encode data)) :as #'nnmatrix-json-parse-buffer))

(defun nnmatrix-live--room (bob name &optional encrypted)
  "Make the room NAME as BOB, ENCRYPTED if so, with Alice in it; return its ID."
  (let ((id (nnmatrix-get
             (nnmatrix-api-wait bob "createRoom" :method 'post
               :data `((name . ,name) (preset . "public_chat")
                       (initial_state . ,(if encrypted
                                             [((type . "m.room.encryption") (state_key . "")
                                               (content (algorithm . "m.megolm.v1.aes-sha2")))]
                                           []))))
             'room_id)))
    (nnmatrix-api-wait (nnmatrix-session "@alice:localhost") (format "join/%s" (url-hexify-string id))
      :method 'post :data nil)
    id))

(defun nnmatrix-live--send (session room-id text)
  "Send TEXT to ROOM-ID on SESSION; return the event's ID."
  (nnmatrix-post--send session room-id (nnmatrix--transaction-id session)
                       `((msgtype . "m.text") (body . ,text))))

(defun nnmatrix-live--texts (session room-id)
  "Return the texts of ROOM-ID in SESSION's store, in order."
  (mapcar #'car (nnmatrix-store--select
                 (nnmatrix-session-store session)
                 "SELECT text FROM event WHERE room = ? AND conv IS NOT NULL ORDER BY ord" room-id)))

(defun nnmatrix-live--unread (session room-id)
  "Return the texts of ROOM-ID in SESSION's store that are unread."
  (mapcar #'car (nnmatrix-store--select
                 (nnmatrix-session-store session)
                 "SELECT e.text FROM event e JOIN article a ON a.event = e.id
                  WHERE e.room = ? AND a.read = 0 ORDER BY e.ord" room-id)))

(defun nnmatrix-live--count (room-id)
  "Return the homeserver's count of unread messages in ROOM-ID for Alice."
  (let ((answer (nnmatrix-live--phone
                 ;; Synapse gives the same request the same answer for a while.
                 'get (format "sync?timeout=0&filter=%s"
                              (url-hexify-string (format "{\"room\":{\"timeline\":{\"limit\":%d}}}"
                                                         (cl-incf nnmatrix-live--limit)))))))
    (or (nnmatrix-get answer 'rooms 'join (intern room-id) 'unread_notifications 'notification_count) 0)))

(defun nnmatrix-live--numbers (from to prefix)
  "Return the texts PREFIX with the numbers FROM to TO."
  (cl-loop for n from from to to collect (format "%s%d" prefix n)))

(defun nnmatrix-live--in-summary (room-id function &optional which)
  "Call FUNCTION in a summary of ROOM-ID's group, on its message WHICH.
That is a text; without it, the latest."
  (let* ((store (nnmatrix-session-store (nnmatrix-session "@alice:localhost")))
         (group (plist-get (nnmatrix-store-room store room-id) :group))
         (event-id (if which
                       (caar (nnmatrix-store--select
                              store "SELECT eid FROM event WHERE room = ? AND text = ? AND conv IS NOT NULL" room-id which))
                     (nnmatrix-store-latest store room-id t))))
    ;; Idle timers do not run in batch mode.
    (nnmatrix--refresh)
    (nnmatrix-test-enter group t)
    (with-current-buffer gnus-summary-buffer
      (unless (gnus-summary-goto-subject (cdr (nnmatrix-store-number store event-id)))
        (error "Not in the summary: %s" (or which "the latest")))
      (save-window-excursion (funcall function))
      (when (gnus-buffer-live-p gnus-summary-buffer)
        (with-current-buffer gnus-summary-buffer (gnus-summary-exit))))))

(defun nnmatrix-live--reply (room-id text &optional which quote)
  "Answer the message WHICH (or the latest) of ROOM-ID with TEXT, from Gnus.
With QUOTE, quote it."
  (nnmatrix-live--in-summary
   room-id
   (lambda ()
     (gnus-summary-followup (and quote (list (gnus-summary-article-number))))
     (goto-char (point-max))
     (insert text)
     (message-send)
     (nnmatrix-live--check (format "Gnus says it sent %S" (car (split-string text "\n"))) (not (buffer-modified-p)))
     (set-buffer-modified-p nil)
     (kill-buffer))
   which))

(defun nnmatrix-live--raw (bob room-id text)
  "Return the content of the message TEXT of ROOM-ID as BOB's store has it."
  (nnmatrix-json-parse
   (caar (nnmatrix-store--select (nnmatrix-session-store bob)
                                 "SELECT content FROM event WHERE room = ? AND text LIKE ? AND conv IS NOT NULL"
                                 room-id (concat text "%")))))

(defun nnmatrix-live--test (dir)
  "Run the test, with files in DIR."
  (let* ((gnus-directory dir) (nnmatrix-directory dir)
         (nnmatrix-sessions-file (expand-file-name "sessions.eld" dir))
         (nnmatrix-media-directory (expand-file-name "media/" dir))
         (nnmatrix-sync-wait 5)
         (nnmatrix-sync-protocol (intern (or (getenv "NNMATRIX_LIVE_PROTOCOL") "auto")))
         alice bob plain secret)
    (setq nnmatrix-e2ee-program (getenv "NNMATRIX_E2EE_PROGRAM")
          nnmatrix-e2ee-config-file (getenv "NNMATRIX_LIVE_PROXY_CONFIG")
          nnmatrix-e2ee-auto-install nil)
    (setq alice (nnmatrix-live--login "alice") bob (nnmatrix-live--login "bob"))
    (nnmatrix-live--say "     syncing by %s" (nnmatrix-session-protocol alice))
    (nnmatrix-live--check "the sessions file is private" (= #o600 (file-modes nnmatrix-sessions-file)))
    (setq nnmatrix-live--phone
          (nnmatrix-get (nnmatrix-live--phone 'post "login" '((type . "m.login.password") (password . "alicepw")
                                                              (identifier (type . "m.id.user") (user . "alice"))))
                        'access_token))
    (nnmatrix-test--start-gnus dir '(nnmatrix "x" (nnmatrix-user-id "@alice:localhost")))
    (nnmatrix-live--check "Gnus has opened the server" (gnus-server-opened "nnmatrix:x"))
    ;; Tuwunel greets the first account in a room of its own.
    (nnmatrix-store--execute (nnmatrix-session-store alice) "UPDATE article SET read = 1")

    ;; Plain messages, read here.
    (setq plain (nnmatrix-live--room bob "Plain"))
    (dolist (text (nnmatrix-live--numbers 1 3 "p")) (nnmatrix-live--send bob plain text))
    (nnmatrix-live--wait "Alice has Bob's messages, unread"
                         (lambda () (equal (nnmatrix-live--unread alice plain) '("p1" "p2" "p3"))))
    (nnmatrix--refresh)
    (nnmatrix-live--check "Gnus has subscribed to the group" (gnus-get-info "nnmatrix+x:matrix"))
    (nnmatrix-live--check "Gnus counts three" (= 3 (gnus-group-unread "nnmatrix+x:matrix")))
    (nnmatrix-live--say "     the homeserver counts %d" (nnmatrix-live--count plain))
    (nnmatrix-test-enter "matrix")
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-catchup t t)
      (gnus-summary-exit))
    (nnmatrix-live--wait "read in Gnus, the homeserver counts none" (lambda () (zerop (nnmatrix-live--count plain))))
    (nnmatrix-live--wait "the receipt is noted" (lambda () (null (nnmatrix-store-receipts (nnmatrix-session-store alice)))))

    ;; Read on the phone.
    (let ((ids (mapcar (lambda (text) (nnmatrix-live--send bob plain text)) (nnmatrix-live--numbers 4 6 "p"))))
      (nnmatrix-live--wait "three more" (lambda () (length= (nnmatrix-live--unread alice plain) 3)))
      (nnmatrix-live--phone 'post (format "rooms/%s/receipt/m.read/%s" (url-hexify-string plain) (url-hexify-string (nth 1 ids))) nil)
      (nnmatrix-live--wait "read on the phone up to the second of them"
                           (lambda () (not (length= (nnmatrix-live--unread alice plain) 3))))
      (nnmatrix-live--say "     the homeserver counts %d" (nnmatrix-live--count plain))
      (nnmatrix-live--wait "only those" (lambda () (equal (nnmatrix-live--unread alice plain) '("p6"))))
      (nnmatrix-live--phone 'post (format "rooms/%s/receipt/m.read/%s" (url-hexify-string plain) (url-hexify-string (nth 2 ids))) nil)
      (nnmatrix-live--wait "and all of them" (lambda () (null (nnmatrix-live--unread alice plain)))))

    ;; A muted room, whose count is always zero.
    (let ((muted (nnmatrix-live--room bob "Muted")))
      (nnmatrix-live--phone 'put (format "pushrules/global/override/%s" (url-hexify-string muted))
                            `((conditions . [((kind . "event_match") (key . "room_id") (pattern . ,muted))]) (actions . [])))
      (nnmatrix-live--send bob muted "m1")
      (nnmatrix-live--wait "a muted room's message" (lambda () (member "m1" (nnmatrix-live--texts alice muted))))
      (nnmatrix-live--send bob muted "m2")
      (let ((id (nnmatrix-live--send bob muted "m3")))
        (nnmatrix-live--wait "is unread all the same" (lambda () (member "m3" (nnmatrix-live--unread alice muted))))
        (nnmatrix-live--phone 'post (format "rooms/%s/receipt/m.read.private/%s" (url-hexify-string muted) (url-hexify-string id)) nil)
        (nnmatrix-live--wait "until read on the phone, privately" (lambda () (null (nnmatrix-live--unread alice muted))))))

    ;; Away for a while.
    (let ((before (length (nnmatrix-live--texts alice plain))))
      (nnmatrix-disconnect "@alice:localhost")
      (dolist (text (nnmatrix-live--numbers 1 130 "away")) (nnmatrix-live--send bob plain text))
      (nnmatrix-connect "@alice:localhost")
      (nnmatrix-live--wait "back, what was missed is there, all of it and in order"
                           (lambda () (equal (nthcdr before (nnmatrix-live--texts alice plain)) (nnmatrix-live--numbers 1 130 "away")))
                           60)
      (nnmatrix-live--check "with numbers in the same order"
                            (let ((numbers (mapcar #'car (nnmatrix-store--select
                                                          (nnmatrix-session-store alice)
                                                          "SELECT a.num FROM article a JOIN event e ON e.id = a.event WHERE e.room = ? ORDER BY e.ord" plain))))
                              (equal numbers (sort (copy-sequence numbers) #'<)))))

    ;; History from before Alice joined.
    (let ((old (nnmatrix-get (nnmatrix-api-wait bob "createRoom" :method 'post :data '((name . "Old") (preset . "public_chat"))) 'room_id)))
      (dolist (text (nnmatrix-live--numbers 1 230 "h")) (nnmatrix-live--send bob old text))
      (nnmatrix-api-wait alice (format "join/%s" (url-hexify-string old)) :method 'post :data nil)
      (nnmatrix-live--wait "a room with history" (lambda () (nnmatrix-live--texts alice old)) 60)
      (nnmatrix-live--say "     it starts with %d messages" (length (nnmatrix-live--texts alice old)))
      (nnmatrix-live--in-summary old (lambda () (nnmatrix-summary-older 9)))
      (nnmatrix-live--check "is fetched to its beginning" (equal (nnmatrix-live--texts alice old) (nnmatrix-live--numbers 1 230 "h")))
      (nnmatrix-live--check "where nothing is missing" (null (nnmatrix-fetch-older alice old))))

    ;; Encrypted, and written from Gnus.
    (setq nnmatrix-sending t)
    (setq secret (nnmatrix-live--room bob "Secret 秘密" t))
    (nnmatrix-live--wait "Bob sees Alice in the encrypted room"
                         (lambda () (nnmatrix-store-member-name (nnmatrix-session-store bob) secret "@alice:localhost")))
    (nnmatrix-live--send bob secret "hush é")
    (nnmatrix-live--wait "an encrypted message is read" (lambda () (member "hush é" (nnmatrix-live--texts alice secret))))
    (nnmatrix-live--check "and known to be encrypted"
                          (equal '((1 1)) (nnmatrix-store--select (nnmatrix-session-store alice)
                                                                  "SELECT e.encrypted, r.encrypted FROM event e JOIN room r ON r.id = e.room WHERE e.text = 'hush é'")))
    (nnmatrix-live--reply secret "Sure, *really* & <truly>\nsecond line, @bob")
    (nnmatrix-live--wait "Bob has Alice's answer" (lambda () (cl-find-if (lambda (text) (string-prefix-p "Sure" text)) (nnmatrix-live--texts bob secret))))
    (let ((content (nnmatrix-live--raw bob secret "Sure")))
      (nnmatrix-live--check "its HTML is from Org, its lines kept"
                            (string-match-p "Sure, <b>really</b> &amp; &lt;truly&gt;<br\\( /\\)?>\n?second line, <a href=\"https://matrix.to/#/@bob:localhost\">bob</a>"
                                            (nnmatrix-get content 'formatted_body)))
      (nnmatrix-live--check "it mentions Bob" (equal (nnmatrix-get content 'm.mentions 'user_ids) ["@bob:localhost"]))
      (nnmatrix-live--check "and is no reply, answering the latest" (null (nnmatrix-get content 'm.relates_to))))
    (nnmatrix-live--wait "it comes back to Alice, read"
                         (lambda () (and (length= (nnmatrix-live--texts alice secret) 2) (not (member "Sure" (nnmatrix-live--unread alice secret))))))
    (nnmatrix-live--reply secret "To the first one" "hush é" t)
    (nnmatrix-live--wait "an answer to an older message" (lambda () (cl-find-if (lambda (text) (string-search "To the first" text)) (nnmatrix-live--texts bob secret))))
    (let ((content (nnmatrix-json-parse (caar (nnmatrix-store--select (nnmatrix-session-store bob) "SELECT content FROM event WHERE text LIKE '%To the first%'")))))
      (nnmatrix-live--check "is a reply" (stringp (nnmatrix-get content 'm.relates_to 'm.in_reply_to 'event_id)))
      (nnmatrix-live--check "with its quotation" (string-search "<blockquote>" (nnmatrix-get content 'formatted_body))))
    ;; A plain word or two has no HTML.
    (nnmatrix-live--reply secret "Just words.")
    (nnmatrix-live--wait "plain text" (lambda () (member "Just words." (nnmatrix-live--texts bob secret))))
    (nnmatrix-live--check "is sent as that" (null (nnmatrix-get (nnmatrix-live--raw bob secret "Just words") 'formatted_body)))
    ;; Edited, reacted to, redacted.
    (nnmatrix-live--wait "which Alice has" (lambda () (member "Just words." (nnmatrix-live--texts alice secret))))
    (nnmatrix-live--in-summary
     secret (lambda ()
              (nnmatrix-summary-edit)
              (nnmatrix-live--check "a draft has the text to edit" (progn (message-goto-body) (looking-at-p "Just words\\.\n?\\'")))
              (delete-region (point) (point-max))
              (insert "Better words.")
              (message-send) (set-buffer-modified-p nil) (kill-buffer))
     "Just words.")
    (nnmatrix-live--wait "Bob has it edited" (lambda () (member "Better words." (nnmatrix-live--texts bob secret))))
    (nnmatrix-live--wait "and so has Alice" (lambda () (member "Better words." (nnmatrix-live--texts alice secret))))
    (nnmatrix-live--in-summary secret (lambda () (nnmatrix-summary-react "👍")) "hush é")
    (nnmatrix-live--wait "Bob has the reaction"
                         (lambda () (nnmatrix-store--select (nnmatrix-session-store bob) "SELECT 1 FROM reaction WHERE key = '👍'")))
    ;; By Gnus's own command.
    (nnmatrix-live--in-summary
     secret (lambda () (cl-letf (((symbol-function 'yes-or-no-p) #'always)) (gnus-summary-cancel-article))) "Better words.")
    (nnmatrix-live--wait "cancelled in Gnus, it is redacted for Bob"
                         (lambda () (nnmatrix-store--select (nnmatrix-session-store bob)
                                                            "SELECT 1 FROM redaction d JOIN event e ON e.eid = d.target WHERE e.text LIKE '%words%'")))
    ;; Not somebody else's.
    (nnmatrix-live--check "Bob's message cannot be edited"
                          (condition-case nil (progn (nnmatrix-live--in-summary secret #'nnmatrix-summary-edit "hush é") nil) (user-error t)))

    ;; A file, there and back.
    (let ((file (expand-file-name "notes é.txt" dir)))
      (with-temp-file file (insert "in the file"))
      (nnmatrix-live--in-summary
       secret (lambda ()
                (gnus-summary-followup nil)
                (goto-char (point-max))
                (insert "See this")
                (mml-attach-file file "text/plain" nil "attachment")
                (message-send) (set-buffer-modified-p nil) (kill-buffer))))
    (nnmatrix-live--wait "a file" (lambda () (member "[file: notes é.txt]" (nnmatrix-live--texts bob secret))))
    (nnmatrix-live--check "with the text beside it" (member "See this" (nnmatrix-live--texts bob secret)))
    (nnmatrix-live--check "can be fetched, decrypted"
                          (equal "in the file"
                                 (nnmatrix-fetch-media bob (nnmatrix-event-file-url (nnmatrix-live--raw bob secret "[file")))))

    ;; Starting again.
    (let ((texts (nnmatrix-live--texts alice secret)) (position (nnmatrix-session-pos alice)))
      (nnmatrix-test--stop-gnus)
      (nnmatrix-live--check "leaving Gnus disconnects" (not (nnmatrix-session-connected-p alice)))
      (setq nnmatrix-sessions nil nnmatrix-sync--sessions-read nil)
      (nnmatrix-connect "@bob:localhost")
      (setq bob (nnmatrix-session "@bob:localhost"))
      (nnmatrix-live--wait "Bob is back" (lambda () (nnmatrix-session-has-synced-p bob)))
      (nnmatrix-live--send bob secret "after the restart")
      (nnmatrix-connect "@alice:localhost")
      (setq alice (nnmatrix-session "@alice:localhost"))
      (nnmatrix-live--wait "started again, Alice goes on where she was"
                           (lambda () (equal (nnmatrix-live--texts alice secret) (append texts '("after the restart")))))
      (nnmatrix-live--check "without a new login" (nnmatrix-session-token alice))
      (nnmatrix-live--say "     from position %s" position))
    ;; As after an upgrade of the store: all rooms are told again.
    (cl-flet ((all () (nnmatrix-store--select
                       (nnmatrix-session-store alice)
                       "SELECT e.eid, e.room, e.conv, a.grp, a.num, a.read FROM event e
                          JOIN article a ON a.event = e.id ORDER BY e.eid")))
      (let ((before (all)))
        (nnmatrix-disconnect "@alice:localhost")
        (setf (nnmatrix-session-pos alice) nil)
        (nnmatrix-store--execute (nnmatrix-session-open-store alice) "DELETE FROM meta WHERE key = 'pos'")
        (nnmatrix-connect "@alice:localhost")
        (setq alice (nnmatrix-session "@alice:localhost"))
        (nnmatrix-live--wait "from no position, Alice syncs anew"
                             (lambda () (and (nnmatrix-session-has-synced-p alice)
                                             (null (nnmatrix-session-filling alice)))))
        (nnmatrix-live--check "with every message there once, as it was, read or not"
                              (and before (equal before (all))))))
    (nnmatrix-live--check "no message was left undecrypted"
                          (equal '((0)) (nnmatrix-store--select (nnmatrix-session-store alice) "SELECT COUNT(*) FROM event WHERE utd = 1")))
    (nnmatrix-logout "@alice:localhost")
    (nnmatrix-live--check "logged out, no token is kept"
                          (not (string-search "alice" (with-temp-buffer (insert-file-contents nnmatrix-sessions-file) (buffer-string)))))
    (nnmatrix-disconnect "@bob:localhost")))

(defun nnmatrix-live-run ()
  "Run the test; exit 0 if it passes."
  (condition-case err
      (progn (nnmatrix-live--test (file-name-as-directory (expand-file-name "gnus" (getenv "HOME"))))
             (nnmatrix-live--say "PASSED")
             (kill-emacs 0))
    (error
     (nnmatrix-live--say "FAILED: %s" (error-message-string err))
     (when-let* ((buffer (get-buffer "*Messages*")))
       (nnmatrix-live--say "--- messages\n%s" (with-current-buffer buffer (buffer-substring (max (point-min) (- (point-max) 1500)) (point-max)))))
     (nnmatrix-live--say "--- proxy\n%s" (nnmatrix-e2ee--log-tail 12))
     (kill-emacs 1))))

(provide 'nnmatrix-live)

;;; nnmatrix-live.el ends here
