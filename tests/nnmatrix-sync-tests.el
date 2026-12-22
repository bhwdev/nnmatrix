;;; nnmatrix-sync-tests.el --- Tests for nnmatrix-sync and nnmatrix-codec  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'nnmatrix)
(require 'nnmatrix-test-lib)

(defconst nnmatrix-sync-tests--directory (file-name-directory (or load-file-name buffer-file-name))
  "The directory of this file.")

(defvar nnmatrix-sync-tests--pending nil
  "Requests not answered yet, the first first, as (ENDPOINT . ARGUMENTS).")

(defmacro nnmatrix-sync-tests--with-session (session store &rest body)
  "Evaluate BODY with SESSION, connected, and its STORE; requests wait for an answer.
See `nnmatrix-sync-tests--answer'."
  (declare (indent 2) (debug t))
  `(nnmatrix-test-with-store ,store
     (let* ((,session (make-nnmatrix-session :user-id "@me:x" :homeserver "https://x" :token "t" :store ,store
                                             :connected-p t :protocol 'sss))
            (nnmatrix-sessions (list (cons "@me:x" ,session)))
            (nnmatrix-sync--sessions-read nnmatrix-sessions-file)
            (nnmatrix-sync-functions nil) (nnmatrix-sync-tests--pending nil) (inhibit-message t))
       (cl-letf (((symbol-function 'nnmatrix-api)
                  (lambda (_session endpoint &rest arguments)
                    (setq nnmatrix-sync-tests--pending
                          (append nnmatrix-sync-tests--pending (list (cons endpoint arguments))))
                    nil))
                 ((symbol-function 'nnmatrix-e2ee--on-disconnect) #'ignore))
         (unwind-protect (progn ,@body)
           (when (timerp (nnmatrix-session-timer ,session))
             (cancel-timer (nnmatrix-session-timer ,session))))))))

(defun nnmatrix-sync-tests--take (pattern)
  "Take the first pending request whose endpoint matches PATTERN; return it."
  (let ((request (cl-find-if (lambda (request) (string-match-p pattern (car request)))
                             nnmatrix-sync-tests--pending)))
    (should request)
    (setq nnmatrix-sync-tests--pending (delq request nnmatrix-sync-tests--pending))
    request))

(defun nnmatrix-sync-tests--answer (pattern answer)
  "Answer the first pending request matching PATTERN with ANSWER; return it."
  (let ((request (nnmatrix-sync-tests--take pattern)))
    (funcall (plist-get (cdr request) :then) answer)
    request))

(defun nnmatrix-sync-tests--fail (pattern &optional status code curl)
  "Fail the first pending request matching PATTERN, as STATUS with errcode CODE.
Or as the error CURL of curl's, (NUMBER . TEXT)."
  (let ((request (nnmatrix-sync-tests--take pattern)))
    (funcall (plist-get (cdr request) :else)
             (make-plz-error
              :curl-error curl
              :response (and status (make-plz-response :status status
                                                       :body (format "{\"errcode\":%S,\"error\":\"no\"}" (or code "M_X"))))))
    request))

(defun nnmatrix-sync-tests--pos (request)
  "Return the position REQUEST, to sync, goes on from."
  (cadr (assoc "pos" (plist-get (cdr request) :params))))

(defun nnmatrix-sync-tests--response (pos &rest rooms)
  "Return a sliding sync response ending at POS with ROOMS, (ID . EVENTS)."
  `((pos . ,pos) (rooms . ,(cl-loop for (id . events) in rooms
                                    collect `(,(intern id) (membership . "join") (timeline . ,(vconcat events)))))))

(defun nnmatrix-sync-tests--fixture (name)
  "Return the JSON of the fixture NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "fixtures/" name) nnmatrix-sync-tests--directory))
    (nnmatrix-json-parse-buffer)))

(ert-deftest nnmatrix-sync-goes-on ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-sync session)
    (should-not (nnmatrix-sync-tests--pos (nnmatrix-sync-tests--answer
                                           "sync" (nnmatrix-sync-tests--response "1" (cons "!a" (nnmatrix-test-messages 1 1))))))
    (should (equal (nnmatrix-store-meta store "pos") "sss:1"))
    ;; No news: asked again, but nothing is written.
    (should (equal "1" (nnmatrix-sync-tests--pos (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "2")))))
    (should (equal (nnmatrix-store-meta store "pos") "sss:1"))
    ;; Until it disconnects.
    (nnmatrix-disconnect "@me:x")
    (should (equal (nnmatrix-store-meta store "pos") "sss:2"))))

(ert-deftest nnmatrix-sync-after-a-lost-position ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)) :pos "sss:9")
    (setf (nnmatrix-session-pos session) "9")
    (nnmatrix-sync session)
    (should (equal "9" (nnmatrix-sync-tests--pos (nnmatrix-sync-tests--fail "sync" 400 "M_UNKNOWN_POS"))))
    ;; At once, from the beginning.
    (should-not (nnmatrix-sync-tests--pos (car nnmatrix-sync-tests--pending)))))

(ert-deftest nnmatrix-sync-retries-later-and-later ()
  (nnmatrix-sync-tests--with-session session store
    (let ((delays nil))
      (cl-letf (((symbol-function 'run-at-time) (lambda (time &rest _) (push time delays) nil)))
        (dotimes (_ 9)
          (nnmatrix-sync session)
          (nnmatrix-sync-tests--fail "sync" nil nil '(7 . "Couldn't connect"))))
      (should (equal (nreverse delays) '(0.1 1 2 4 8 16 32 60 60)))
      (should (equal (nnmatrix-session-error session) "Couldn't connect"))
      (nnmatrix-sync session)
      (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "1"))
      (should-not (nnmatrix-session-error session))
      (should (zerop (nnmatrix-session-retry-delay session))))))

(ert-deftest nnmatrix-sync-stops-when-logged-out ()
  (nnmatrix-sync-tests--with-session session store
    (let ((warning nil))
      (cl-letf (((symbol-function 'display-warning) (lambda (_ text &rest _) (setq warning text))))
        (nnmatrix-sync session)
        (nnmatrix-sync-tests--fail "sync" 401 "M_UNKNOWN_TOKEN"))
      (should-not (nnmatrix-session-connected-p session))
      (should (string-search "nnmatrix-login" warning))
      (should-not nnmatrix-sync-tests--pending))))

(ert-deftest nnmatrix-sync-falls-back-to-v3 ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--fail "simplified" 404 "M_UNRECOGNIZED")
    (should (eq 'v3 (nnmatrix-session-protocol session)))
    (should (equal "sync" (caar nnmatrix-sync-tests--pending)))))

(ert-deftest nnmatrix-sync-one-bad-room-loses-only-itself ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-sync session)
    (let ((insert (symbol-function 'nnmatrix-store--insert)))
      (cl-letf (((symbol-function 'nnmatrix-store--insert)
                 (lambda (store room-id &rest arguments)
                   (if (equal room-id "!b") (error "No") (apply insert store room-id arguments)))))
        (nnmatrix-sync-tests--answer
         "sync" (nnmatrix-sync-tests--response "1" (cons "!a" (nnmatrix-test-messages 1 1))
                                               (cons "!b" (nnmatrix-test-messages 2 2))
                                               (cons "!c" (nnmatrix-test-messages 3 3))))))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m3")))
    ;; And is not asked for again.
    (should (equal (nnmatrix-store-meta store "pos") "sss:1"))
    (should (equal "1" (nnmatrix-sync-tests--pos (nnmatrix-sync-tests--take "sync"))))))

(ert-deftest nnmatrix-sync-unsound-events-are-left-out ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--answer
     "sync" (nnmatrix-sync-tests--response
             "1" (cons "!a" `(((event_id . "$bad") (type . "m.room.message") (sender . 7)
                               (origin_server_ts . "then") (content (body . 3)))
                              :null
                              ((event_id . "$odd") (type . "m.room.message") (sender . "@al:x") (origin_server_ts . 1)
                               (content (msgtype . 4) (body . 3) (m.relates_to . "what")
                                        (m.mentions . "all") (format . "org.matrix.custom.html") (formatted_body . 5)))
                              ,(nnmatrix-test-message 2)))))
    (should (equal (nnmatrix-test-texts store "matrix") '("" "m2")))
    (with-temp-buffer
      (dolist (message (nnmatrix-store-messages store "matrix" 0 most-positive-fixnum))
        (nnmatrix-article-insert-nov message)
        (nnmatrix-article-insert session message "matrix")))))

(ert-deftest nnmatrix-sync-fills-a-gap-over-pages ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 2)))
    (setf (nnmatrix-session-pos session) "1" (nnmatrix-session-has-synced-p session) t)
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--answer
     "sync" `((pos . "2") (rooms (!a (limited . t) (membership . "join") (timeline . ,(vconcat (nnmatrix-test-messages 9 9)))))))
    (cl-flet ((page (from to token) `((chunk . ,(vconcat (reverse (nnmatrix-test-messages from to)))) (end . ,token))))
      (nnmatrix-sync-tests--answer "messages" (page 6 9 "t6"))
      ;; One more arrives before the last page.
      (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "3" (cons "!a" (nnmatrix-test-messages 10 10))))
      (should (equal "t6" (cadr (assoc "from" (plist-get (cdr (nnmatrix-sync-tests--answer "messages" (page 2 5 "t2"))) :params)))))
      (should (equal (nnmatrix-test-texts store "matrix") (cl-loop for n from 1 to 9 collect (format "m%d" n))))
      ;; It is fetched after that, with what came since.
      (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "4" (cons "!a" (nnmatrix-test-messages 11 11))))
      (nnmatrix-sync-tests--answer "messages" (page 8 11 "t8"))
      (nnmatrix-sync-tests--answer "messages" (page 10 11 "t10")))
    (should (equal (nnmatrix-test-texts store "matrix") (cl-loop for n from 1 to 11 collect (format "m%d" n))))
    (should-not (nnmatrix-store-stale-rooms store))
    (should-not (nnmatrix-session-filling session))))

(ert-deftest nnmatrix-sync-gap-survives-a-restart ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 2)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :limited t :timeline (nnmatrix-test-messages 4 4)))
    ;; Emacs was killed here.  The next connection has nothing new to say.
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "5"))
    (nnmatrix-sync-tests--answer "messages" `((chunk . ,(vconcat (reverse (nnmatrix-test-messages 1 4)))) (end . "t")))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2" "m3" "m4")))))

(ert-deftest nnmatrix-sync-receipts-wait-for-a-connection ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-store-acknowledge store "matrix" 1000001 1000001)
    (setf (nnmatrix-session-connected-p session) nil)
    (nnmatrix-send-receipts session)
    (should-not nnmatrix-sync-tests--pending)
    (setf (nnmatrix-session-connected-p session) t)
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "1"))
    (nnmatrix-send-receipts session)
    ;; One at a time; what fails is tried again after the next sync.
    (nnmatrix-sync-tests--fail "read_markers" 502)
    (should-not (cl-find "read_markers" nnmatrix-sync-tests--pending :key #'car :test #'string-search))
    (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "2"))
    (nnmatrix-sync-tests--answer "read_markers" nil)
    (should-not (nnmatrix-store-receipts store))))

(ert-deftest nnmatrix-sync-sessions-are-kept-privately ()
  (let* ((dir (make-temp-file "nnmatrix-test" t)) (nnmatrix-directory dir)
         (nnmatrix-sessions-file (expand-file-name "new/sessions.eld" dir))
         (nnmatrix-sessions (list (cons "@me:x" (make-nnmatrix-session :user-id "@me:x" :homeserver "https://x"
                                                                       :token "secret" :device-id "D")))))
    (unwind-protect
        (progn
          (nnmatrix-sync--write-sessions)
          (should (= #o600 (file-modes nnmatrix-sessions-file)))
          (setq nnmatrix-sessions nil)
          (let* ((nnmatrix-sync--sessions-read nil) (session (nnmatrix-session "@me:x")))
            (should (equal (list (nnmatrix-session-token session) (nnmatrix-session-device-id session)) '("secret" "D")))
            (should-not (nnmatrix-session-connected-p session))))
      (delete-directory dir t))))

(ert-deftest nnmatrix-sync-asks-again-for-the-undecrypted ()
  (nnmatrix-sync-tests--with-session session store
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (cl-loop for n from 1 to 3 collect
                                                       (nnmatrix-test-message n :body "?" :unsigned `((,nnmatrix-event-marker (utd . t)))))))
    (nnmatrix-sync session)
    (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "1"))
    ;; As are the push rules.
    (nnmatrix-sync-tests--answer "pushrules/" '((global (room . []))))
    (should (equal (nnmatrix-store-push-rules store) '((room . []))))
    (nnmatrix-sync-tests--answer "event/%243" (nnmatrix-test-message 3 :thread "$1" :unsigned `((,nnmatrix-event-marker (decrypted . t)))))
    ;; Still not, and not there any more.
    (nnmatrix-sync-tests--answer "event/%242" (nnmatrix-test-message 2 :unsigned `((,nnmatrix-event-marker (utd . t)))))
    (nnmatrix-sync-tests--fail "event/%241" 404)
    (should (equal (nnmatrix-test-texts store "matrix") '("?" "?" "m3")))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))
    ;; It turns out to be in a thread.
    (should (equal (nnmatrix-message-conversation (nnmatrix-store-message store "$3")) "$1"))
    (should (equal (nnmatrix-store-undecrypted store) '(("!a" . "$2") ("!a" . "$1"))))
    ;; Once for each connection.
    (nnmatrix-sync-tests--answer "sync" (nnmatrix-sync-tests--response "2"))
    (should (length= nnmatrix-sync-tests--pending 1))))

;;;; Responses

(ert-deftest nnmatrix-codec-reads-sliding-sync ()
  (let* ((response (nnmatrix-codec-response 'sss (nnmatrix-sync-tests--fixture "sss-incremental.json")))
         (room (cl-find "!room:example.org" (plist-get response :rooms) :key (lambda (r) (plist-get r :id)) :test #'equal)))
    (should (equal (plist-get response :pos) "11"))
    (should (= 3 (plist-get response :count)))
    (should (plist-get room :limited))
    (should (equal (plist-get room :prev-batch) "p10"))
    (should (eql 2 (nnmatrix-get (plist-get room :counts) 'notification_count)))
    (should (= 2 (length (plist-get room :timeline))))))

(ert-deftest nnmatrix-codec-reads-v3 ()
  (nnmatrix-test-with-store store
    (dolist (name '("sync-v3-initial.json" "sync-v3-incremental.json" "sync-v3-limited.json"))
      (let ((response (nnmatrix-codec-response 'v3 (nnmatrix-sync-tests--fixture name))))
        (should (stringp (plist-get response :pos)))
        (should (plist-get response :rooms))
        (nnmatrix-store-ingest store response)))
    (should (nnmatrix-store-groups store))))

(ert-deftest nnmatrix-codec-requests-are-valid-json ()
  (let-alist (nnmatrix-json-parse (nnmatrix-json-encode (plist-get (cdr (nnmatrix-codec-request 'sss nil 1 9)) :data)))
    (should (equal .conn_id "nnmatrix"))
    (should (equal .lists.all.ranges [[0 9]]))
    (should (eq t .extensions.receipts.enabled)))
  (should (nnmatrix-json-parse (cadr (assoc "filter" (plist-get (cdr (nnmatrix-codec-request 'v3 "s" 1 9)) :params))))))

(ert-deftest nnmatrix-sync-fetches-awaited-files ()
  "Files asked for while there is no connection come with the next one."
  (nnmatrix-sync-tests--with-session session store
    (let* ((dir (make-temp-file "nnmatrix-test" t))
           (nnmatrix-media-directory (file-name-as-directory dir))
           (kept 0) (then (lambda () (cl-incf kept)))
           (empty '((pos . "1"))))
      (unwind-protect
          (progn
            (setf (nnmatrix-session-connected-p session) nil)
            (nnmatrix-fetch-media-later session "mxc://x/cat" then)
            (should-not nnmatrix-sync-tests--pending)
            (setf (nnmatrix-session-connected-p session) t)
            (nnmatrix-sync session)
            (nnmatrix-sync-tests--answer "sync" empty)
            (should-not (nnmatrix-session-awaited session))
            ;; Out of reach: awaited again, until a sync succeeds after one failed.
            (nnmatrix-sync-tests--fail "media/download/x/cat" nil nil '(7 . "no"))
            (should (= 1 (length (nnmatrix-session-awaited session))))
            (nnmatrix-sync-tests--fail "sync" nil nil '(7 . "no"))
            (nnmatrix-sync session)
            (nnmatrix-sync-tests--answer "sync" empty)
            (nnmatrix-sync-tests--answer "media/download/x/cat" "data")
            (should (= kept 1))
            ;; Refused: given up.
            (nnmatrix-fetch-media-later session "mxc://x/dog" then)
            (nnmatrix-sync-tests--fail "media/download/x/dog" 404 "M_NOT_FOUND")
            (should-not (nnmatrix-session-awaited session))
            (should (= kept 1)))
        (delete-directory dir t)))))

(provide 'nnmatrix-sync-tests)

;;; nnmatrix-sync-tests.el ends here
