;;; nnmatrix-test-lib.el --- Helpers for nnmatrix's tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'cl-lib)
(require 'nnmatrix-store)

(defmacro nnmatrix-test-with-store (store &rest body)
  "Evaluate BODY with STORE bound to a new store of @me:x."
  (declare (indent 1) (debug t))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file "nnmatrix-test" t))
            (nnmatrix-group-rules nil)
            (,store (nnmatrix-store-open (expand-file-name "s.sqlite" ,dir) "@me:x")))
       (unwind-protect (progn ,@body)
         (nnmatrix-store-close ,store)
         (delete-directory ,dir t)))))

(cl-defun nnmatrix-test-message (n &key (sender "@al:x") (body (format "m%d" n)) (ts (* 1000 n))
                                   thread reply content unsigned)
  "Return the message numbered N as a raw event."
  `((event_id . ,(format "$%d" n)) (type . "m.room.message") (sender . ,sender) (origin_server_ts . ,ts)
    (content (msgtype . "m.text") (body . ,body)
             ,@(when thread
                 `((m.relates_to (rel_type . "m.thread") (event_id . ,thread) (is_falling_back . t)
                                 (m.in_reply_to (event_id . ,thread)))))
             ,@(when reply `((m.relates_to (m.in_reply_to (event_id . ,reply)))))
             ,@content)
    ,@(when unsigned `((unsigned . ,unsigned)))))

(defun nnmatrix-test-messages (from to)
  "Return the messages numbered FROM to TO."
  (cl-loop for n from from to to collect (nnmatrix-test-message n)))

(defun nnmatrix-test-reaction (n target key sender)
  "Return the reaction KEY of SENDER to TARGET, numbered N."
  `((event_id . ,(format "$%d" n)) (type . "m.reaction") (sender . ,sender) (origin_server_ts . ,(* 1000 n))
    (content (m.relates_to (rel_type . "m.annotation") (event_id . ,target) (key . ,key)))))

(defun nnmatrix-test-member (user name)
  "Return the membership of USER, called NAME."
  `((event_id . ,(concat "$member-" user)) (type . "m.room.member") (state_key . ,user) (sender . ,user)
    (origin_server_ts . 1) (content (membership . "join") (displayname . ,name))))

(cl-defun nnmatrix-test-room (id &key timeline state name count limited initial prev-batch dm)
  "Return the room ID of a decoded sync response."
  (list :id id :membership 'join :initial initial :name (or name id) :dm dm
        :required-state (vconcat state) :timeline (vconcat timeline)
        :limited limited :prev-batch prev-batch
        :counts (and count `((notification_count . ,count)))))

(defun nnmatrix-test-receipt (room-id event-id &optional ts thread)
  "Return the decoded receipts with one of @me:x's, for EVENT-ID in ROOM-ID."
  `((,room-id . [((type . "m.receipt")
                  (content (,(intern event-id)
                            (m.read (@me:x (ts . ,(or ts 1))
                                           ,@(and thread `((thread_id . ,thread))))))))])))

(cl-defun nnmatrix-test-sync (store room &rest more)
  "Put ROOM, or nil for none, into STORE, with MORE of a decoded response."
  (nnmatrix-store-ingest store `(:rooms ,(and room (list room)) ,@more)))

(defun nnmatrix-test-texts (store group)
  "Return the texts of GROUP's messages in STORE, by number."
  (mapcar #'nnmatrix-message-text (nnmatrix-store-messages store group 0 most-positive-fixnum)))

(defun nnmatrix-test-order (store room-id)
  "Return the IDs of ROOM-ID's events in STORE, in order."
  (mapcar #'car (nnmatrix-store--select store "SELECT eid FROM event WHERE room = ? ORDER BY ord" room-id)))

(defun nnmatrix-test-column (store column)
  "Return COLUMN of the messages in STORE, in order."
  (mapcar #'car (nnmatrix-store--select
                 store (format "SELECT %s FROM event WHERE conv IS NOT NULL ORDER BY ord" column))))

;;;; Gnus

(defvar gnus-newsrc-alist)
(defvar gnus-group-buffer)
(defvar gnus-summary-buffer)
(defvar nnmatrix-directory)
(defvar nnmatrix-sessions-file)
(defvar nnmatrix-connect-on-open)
(defvar nnmatrix-sync--sessions-read)
(defvar nnmatrix--servers)
(defvar nnmatrix-media-directory)

(defvar nnmatrix-test-requests nil
  "Requests made during a test, the last first: lists of endpoint and arguments.")

(defvar nnmatrix-test-answers nil
  "What requests are answered: an alist of regexps of endpoints to functions.
Each is called with the endpoint and the request's arguments; it
returns the response, or signals.")

(defun nnmatrix-test--wait (_session endpoint &rest arguments)
  "Answer a request to ENDPOINT with ARGUMENTS, for `nnmatrix-api-wait'."
  (push (cons endpoint arguments) nnmatrix-test-requests)
  (let ((answer (cl-find-if (lambda (entry) (string-match-p (car entry) endpoint)) nnmatrix-test-answers)))
    (unless answer (error "No answer for %s" endpoint))
    (apply (cdr answer) endpoint arguments)))

(defun nnmatrix-test--request (session endpoint &rest arguments)
  "Answer a request of SESSION to ENDPOINT with ARGUMENTS, for `nnmatrix-api'."
  (let ((answer (apply #'nnmatrix-test--wait session endpoint arguments)))
    (when-let* ((then (plist-get arguments :then)))
      (funcall then answer))
    nil))

(defmacro nnmatrix-test-with-gnus (store &rest body)
  "Evaluate BODY in a running Gnus with a server \"x\" of @me:x, whose store is STORE.
The session is taken for connected; requests are answered as
`nnmatrix-test-answers' has it.  STORE is filled by the first form of
BODY, before Gnus starts."
  (declare (indent 1) (debug t))
  (let ((dir (make-symbol "dir")) (session (make-symbol "session")))
    `(let* ((,dir (file-name-as-directory (make-temp-file "nnmatrix-test" t)))
            (nnmatrix-directory ,dir) (nnmatrix-group-rules nil)
            (nnmatrix-sessions-file (expand-file-name "sessions.eld" ,dir))
            (nnmatrix-sync--sessions-read nnmatrix-sessions-file)
            (nnmatrix-connect-on-open nil) (nnmatrix-media-directory nil)
            (nnmatrix--servers nil) (nnmatrix-test-requests nil) (nnmatrix-test-answers nil)
            (,session (make-nnmatrix-session :user-id "@me:x" :homeserver "https://x" :token "t"
                                             :connected-p t :has-synced-p t :protocol 'sss))
            (nnmatrix-sessions (list (cons "@me:x" ,session)))
            (,store (nnmatrix-session-open-store ,session))
            (inhibit-message t))
       (cl-letf (((symbol-function 'nnmatrix-api) #'nnmatrix-test--request)
                 ((symbol-function 'nnmatrix-api-wait) #'nnmatrix-test--wait)
                 ((symbol-function 'nnmatrix-sync) #'ignore)
                 ((symbol-function 'nnmatrix-e2ee--on-disconnect) #'ignore))
         (unwind-protect
             (progn
               ,(car body)
               (nnmatrix-test--start-gnus ,dir)
               ,@(cdr body))
           (nnmatrix-test--stop-gnus)
           (nnmatrix-store-close ,store)
           (delete-directory ,dir t))))))

(defun nnmatrix-test--start-gnus (dir &optional method)
  "Start Gnus with its files in DIR, and METHOD, by default (nnmatrix \"x\")."
  (setq gnus-home-directory dir
        gnus-directory dir
        gnus-startup-file (expand-file-name "newsrc" dir)
        gnus-init-file nil gnus-site-init-file nil gnus-agent nil
        message-directory (expand-file-name "Mail/" dir)
        gnus-save-newsrc-file nil gnus-read-newsrc-file nil
        gnus-verbose 0 gnus-verbose-backends 0 gnus-novice-user nil gnus-interactive-exit nil
        gnus-use-dribble-file nil
        gnus-select-method '(nnnil "") gnus-secondary-select-methods (list (or method '(nnmatrix "x")))
        gnus-auto-select-first nil gnus-large-newsgroup nil
        ;; Their fontification loops in batch mode.
        gnus-message-highlight-citation nil
        gnus-summary-line-format "%B%s|%f|%N|%U\n"
        gnus-sum-thread-tree-root "" gnus-sum-thread-tree-false-root "~ "
        gnus-sum-thread-tree-single-indent ""
        user-full-name "Me" user-mail-address "me@mail.example" message-signature "Me, of Elsewhere"
        mail-host-address "mail.example")
  (gnus))

(defun nnmatrix-test--stop-gnus ()
  "Stop Gnus, and forget what it knows."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'message-mode)
        (set-buffer-modified-p nil)
        (kill-buffer buffer))))
  (when (gnus-alive-p)
    (with-current-buffer gnus-group-buffer
      (gnus-group-quit)))
  (setq gnus-newsrc-alist nil gnus-killed-list nil gnus-zombie-list nil))

(defun nnmatrix-test-summary (&optional all)
  "Return the lines of the open summary; with ALL, with their marks."
  (with-current-buffer gnus-summary-buffer
    (mapcar (lambda (line)
              (let ((fields (split-string line "|")))
                (if all line (car fields))))
            (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t))))

(defun nnmatrix-test-enter (group &optional all)
  "Open GROUP, on what is unread, or on ALL."
  (with-current-buffer gnus-group-buffer
    (gnus-summary-read-group (concat "nnmatrix+x:" group) all t)))

(provide 'nnmatrix-test-lib)

;;; nnmatrix-test-lib.el ends here
