;;; nnmatrix-sync.el --- Logging in, syncing, fetching and receipts  -*- lexical-binding: t; -*-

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

;; A session logs in once; its access token is then kept in
;; `nnmatrix-sessions-file'.  While it is connected, one request waits at
;; the homeserver for news, which go into the store as they come, each
;; response whole or not at all.  The position it ended at is stored with
;; it, so that after a restart the next one goes on from there.
;;
;; When events are missing between those stored and those sent (a long time
;; without a connection), the room's newest ones are fetched instead, back
;; to one that is stored.

;;; Code:

(require 'cl-lib)
(require 'gnus)
(require 'subr-x)

(require 'nnmatrix-api)
(require 'nnmatrix-codec)
(require 'nnmatrix-e2ee)
(require 'nnmatrix-store)

(declare-function nnmatrix-fetch-awaited-media "nnmatrix-article")
(declare-function nnmatrix-recovery-check "nnmatrix-recovery")

;;;; Options

(defcustom nnmatrix-directory (expand-file-name "nnmatrix/" gnus-directory)
  "Where nnmatrix keeps its stores and logins.
It belongs with Gnus's newsrc file, which names articles by their
numbers in the store."
  :type 'directory
  :group 'nnmatrix)

(defcustom nnmatrix-sessions-file (expand-file-name "sessions.eld" nnmatrix-directory)
  "File the logins are kept in, with their access tokens.
Only its owner can read it."
  :type 'file
  :group 'nnmatrix)

(defcustom nnmatrix-sync-protocol 'auto
  "How to sync.
`auto': by simplified sliding sync (MSC4186) if the homeserver has
it, else by /v3/sync."
  :type '(choice (const :tag "Sliding sync if there is" auto)
                 (const :tag "Sliding sync" sss)
                 (const :tag "/v3/sync" v3))
  :group 'nnmatrix)

(defcustom nnmatrix-sync-wait 30
  "Seconds the homeserver may wait for news before it answers a sync.
With a longer time Emacs wakes up less often, but proxies on the
way may give up first."
  :type 'natnum
  :group 'nnmatrix)

(defcustom nnmatrix-read-receipts 'public
  "Whether others see how far you have read.
`public': they do.  `private': only your own devices do."
  :type '(choice (const public) (const private))
  :group 'nnmatrix)

(defcustom nnmatrix-sso-port 4568
  "Local port that a login in the browser comes back to."
  :type 'natnum
  :group 'nnmatrix)

(defcustom nnmatrix-sync-functions nil
  "Functions called after the store has changed, with the session."
  :type 'hook
  :group 'nnmatrix)

(defvar nnmatrix-login-functions nil
  "Functions called after a login, with the session.")

(defconst nnmatrix-sync--page 100
  "How many events to fetch at a time.")

(defconst nnmatrix-sync--fill-limit 1000
  "How many events to fetch at most to fill a gap by itself.")

(defconst nnmatrix-sync--max-retry-delay 60
  "Most seconds between attempts to sync.")

;;;; Sessions

(defun nnmatrix-session (user-id)
  "Return the session of USER-ID, or nil if it has not logged in."
  (nnmatrix-sync--read-sessions)
  (alist-get user-id nnmatrix-sessions nil nil #'equal))

(defvar nnmatrix-sync--sessions-read nil
  "The `nnmatrix-sessions-file' the sessions are from, or nil.")

(defun nnmatrix-sync--read-sessions ()
  "Read `nnmatrix-sessions-file', once."
  (unless (equal nnmatrix-sync--sessions-read nnmatrix-sessions-file)
    (setq nnmatrix-sync--sessions-read nnmatrix-sessions-file)
    (when (file-readable-p nnmatrix-sessions-file)
      (dolist (plist (with-temp-buffer
                       (insert-file-contents nnmatrix-sessions-file)
                       (read (current-buffer))))
        (pcase-let (((map :user-id :homeserver :token :device-id) plist))
          (unless (alist-get user-id nnmatrix-sessions nil nil #'equal)
            (push (cons user-id (make-nnmatrix-session
                                 :user-id user-id :homeserver homeserver
                                 :token token :device-id device-id))
                  nnmatrix-sessions)))))))

(defun nnmatrix-sync--write-sessions ()
  "Write `nnmatrix-sessions-file'."
  (with-file-modes #o700
    (make-directory (file-name-directory nnmatrix-sessions-file) t))
  (with-file-modes #o600
    (with-temp-file nnmatrix-sessions-file
      (insert ";;; -*- mode: lisp-data; coding: utf-8 -*-\n")
      (let ((print-length nil) (print-level nil))
        (pp (cl-loop for (user-id . session) in nnmatrix-sessions
                     when (nnmatrix-session-token session)
                     collect (list :user-id user-id
                                   :homeserver (nnmatrix-session-homeserver session)
                                   :token (nnmatrix-session-token session)
                                   :device-id (nnmatrix-session-device-id session)))
            (current-buffer)))))
  (set-file-modes nnmatrix-sessions-file #o600))

(defun nnmatrix-read-user-id (prompt &optional connected)
  "Return a user ID that has logged in, asking with PROMPT if there are several.
With CONNECTED, only of sessions that are."
  (nnmatrix-sync--read-sessions)
  (let ((ids (cl-loop for (id . session) in nnmatrix-sessions
                      when (or (not connected) (nnmatrix-session-connected-p session))
                      collect id)))
    (cond ((null ids) (user-error (if connected "Nnmatrix: Not connected"
                                    "Nnmatrix: Not logged in; M-x nnmatrix-login does that")))
          ((cdr ids) (completing-read prompt ids nil t))
          (t (car ids)))))

(defun nnmatrix-session-open-store (session)
  "Open the store of SESSION unless it is open; return it."
  (unless (nnmatrix-store-live-p (nnmatrix-session-store session))
    (let ((user-id (nnmatrix-session-user-id session)))
      (setf (nnmatrix-session-store session)
            (nnmatrix-store-open
             (expand-file-name (concat (replace-regexp-in-string
                                        (rx (not (in "a-zA-Z0-9._-"))) "_"
                                        (string-remove-prefix "@" user-id))
                                       ".sqlite")
                               nnmatrix-directory)
             user-id))))
  (nnmatrix-session-store session))

;;;; Logging in

(defun nnmatrix-sync--homeserver (server-name)
  "Return the base URL of the homeserver of SERVER-NAME, asking if it does not say."
  (or (when-let* ((answer (condition-case nil
                              (plz 'get (format "https://%s/.well-known/matrix/client" server-name)
                                :as #'nnmatrix-json-parse-buffer :connect-timeout 10 :timeout 20)
                            (plz-error nil)))
                  (url (nnmatrix-get answer 'm.homeserver 'base_url))
                  ((string-match-p (rx bos "http" (? "s") "://") url)))
        (string-remove-suffix "/" url))
      (let ((url (read-string (format-prompt "URL of the homeserver" (concat "https://" server-name))
                              nil nil (concat "https://" server-name))))
        (string-remove-suffix "/" (if (string-match-p "://" url) url (concat "https://" url))))))

;;;###autoload
(defun nnmatrix-login (user-id &optional password homeserver)
  "Log in as USER-ID, as a new device, and connect.
With PASSWORD, or one asked for, or in the browser, as the
HOMESERVER has it, whose URL is found from USER-ID unless given.
This is needed once: the login is kept (see `nnmatrix-sessions-file')."
  (interactive (list (read-string "User ID (@name:server): " nil 'nnmatrix-user-id-history)))
  (unless (string-match (rx bos "@" (+ (not (in ": "))) ":" (group (+ (not (in " ")))) eos) user-id)
    (user-error "Nnmatrix: A user ID looks like @name:server"))
  (let* ((server-name (match-string 1 user-id))
         (homeserver (or homeserver (nnmatrix-sync--homeserver server-name)))
         (name (format "nnmatrix: %s@%s" (or user-login-name "?") (system-name)))
         (session (make-nnmatrix-session
                   :user-id user-id :homeserver homeserver
                   ;; The proxy gives a device it has no keys of another ID.
                   :device-id (substring (secure-hash 'sha256 name) 0 32))))
    (when-let* ((old (nnmatrix-session user-id)))
      (nnmatrix-disconnect user-id)
      ;; The same account, so the same store.
      (setf (nnmatrix-session-store session) (nnmatrix-session-store old)))
    (nnmatrix-e2ee-prepare-session session)
    (let* ((flows (mapcar (lambda (flow) (nnmatrix-get flow 'type))
                          (append (nnmatrix-get (nnmatrix-api-wait session "login") 'flows) nil)))
           (login (lambda (credentials)
                    (nnmatrix-sync--logged-in
                     session (nnmatrix-api-wait session "login" :method 'post
                               :data `(,@credentials
                                       (identifier (type . "m.id.user") (user . ,user-id))
                                       (device_id . ,(nnmatrix-session-device-id session))
                                       (initial_device_display_name . ,name)))))))
      (cond
       ((and (member "m.login.password" flows)
             (or password (not (member "m.login.sso" flows))
                 (eq ?p (car (read-multiple-choice
                              "Log in with " '((?p "password") (?b "browser")))))))
        (let ((secret (or password (read-passwd (format "Password of %s: " user-id)))))
          (funcall login `((type . "m.login.password") (password . ,secret)))))
       ((member "m.login.sso" flows)
        (nnmatrix-sync--login-in-browser
         session (lambda (token) (funcall login `((type . "m.login.token") (token . ,token))))))
       (t (user-error "Nnmatrix: %s offers no login nnmatrix can do: %s" homeserver
                      (string-join flows ", ")))))))

(defun nnmatrix-sync--logged-in (session answer)
  "Take up SESSION, whose login got ANSWER."
  (let ((user-id (nnmatrix-session-user-id session)))
    (unless (equal (nnmatrix-get answer 'user_id) user-id)
      (user-error "Nnmatrix: The homeserver logged in %s instead" (nnmatrix-get answer 'user_id)))
    (setf (nnmatrix-session-token session) (nnmatrix-get answer 'access_token)
          (nnmatrix-session-device-id session) (nnmatrix-get answer 'device_id)
          (alist-get user-id nnmatrix-sessions nil nil #'equal) session)
    (nnmatrix-sync--write-sessions)
    (message "Nnmatrix: Logged in as %s" user-id)
    (nnmatrix-connect user-id)
    (run-hook-with-args 'nnmatrix-login-functions session)))

(defun nnmatrix-sync--login-in-browser (session then)
  "Have the user log SESSION in with a browser; call THEN with the token it gets."
  (let* ((secret (substring (secure-hash 'sha256 (format "%S%S%S" (current-time) (emacs-pid) (random)))
                            0 24))
         (server nil)
         (filter (lambda (process string)
                   ;; Only the page we sent the browser to knows the secret.
                   (when (string-match (concat "\\`GET /" secret "\\?\\(?:[^ ]*&\\)?loginToken=\\([^& ]+\\)")
                                       string)
                     (let ((token (url-unhex-string (match-string 1 string))))
                       (process-send-string
                        process "HTTP/1.0 200 OK\r\nContent-Type: text/plain\r\n\r\nLogged in: go back to Emacs.\n")
                       (process-send-eof process)
                       (delete-process server)
                       ;; Out of the filter: this waits for the homeserver.
                       (run-at-time 0 nil then token))))))
    (setq server (make-network-process :name "nnmatrix-login" :family 'ipv4 :host 'local
                                       :service nnmatrix-sso-port :server t :noquery t
                                       :filter filter))
    (run-at-time 300 nil (lambda () (when (process-live-p server) (delete-process server))))
    (browse-url (format "%s/_matrix/client/v3/login/sso/redirect?redirectUrl=%s"
                        (nnmatrix-session-homeserver session)
                        (url-hexify-string (format "http://localhost:%d/%s" nnmatrix-sso-port secret))))
    (message "Nnmatrix: Log in in the browser")))

(defun nnmatrix-logout (user-id)
  "Log USER-ID out: its device is deleted.  What is stored stays."
  (interactive (list (nnmatrix-read-user-id "Log out: ")))
  (let ((session (nnmatrix-session user-id)))
    (when (or (not (called-interactively-p 'any))
              (yes-or-no-p (format "Log out %s, and lose its device and the room keys only it has? "
                                   user-id)))
      (nnmatrix-e2ee-prepare-session session)
      (nnmatrix-disconnect user-id)
      (condition-case err
          (nnmatrix-api-wait session "logout" :method 'post :data nil)
        (nnmatrix-error
         (unless (eql 401 (nnmatrix-error-status (nth 2 err)))
           (signal (car err) (cdr err)))))
      (setf (nnmatrix-session-token session) nil)
      (setq nnmatrix-sessions (assoc-delete-all user-id nnmatrix-sessions))
      (nnmatrix-sync--write-sessions)
      (message "Nnmatrix: Logged %s out" user-id))))

;;;; Connecting

;;;###autoload
(defun nnmatrix-connect (user-id)
  "Connect USER-ID, which has logged in, and keep its store up to date."
  (interactive (list (nnmatrix-read-user-id "Connect: ")))
  (let ((session (or (nnmatrix-session user-id)
                     (user-error "Nnmatrix: %s is not logged in" user-id))))
    (nnmatrix-session-open-store session)
    (unless (nnmatrix-session-connected-p session)
      (nnmatrix-e2ee-prepare-session session)
      (setf (nnmatrix-session-connected-p session) t
            (nnmatrix-session-has-synced-p session) nil
            (nnmatrix-session-retry-delay session) 0
            (nnmatrix-session-filling session) nil
            (nnmatrix-session-sending session) nil)
      (nnmatrix-sync session))))

(defun nnmatrix-disconnect (user-id)
  "Disconnect USER-ID until the next \\[nnmatrix-connect].
What is stored can still be read."
  (interactive (list (nnmatrix-read-user-id "Disconnect: " t)))
  (when-let* ((session (nnmatrix-session user-id)))
    (let ((was (nnmatrix-session-connected-p session)))
      (setf (nnmatrix-session-connected-p session) nil)
      (nnmatrix--kill-request (nnmatrix-session-process session))
      (setf (nnmatrix-session-process session) nil)
      (when (timerp (nnmatrix-session-timer session))
        (cancel-timer (nnmatrix-session-timer session)))
      (setf (nnmatrix-session-timer session) nil)
      (nnmatrix-sync--store-position session)
      (when was
        (nnmatrix-e2ee--on-disconnect)
        (message "Nnmatrix: Disconnected %s" user-id)))))

(defun nnmatrix-sync--store-position (session)
  "Store where SESSION's last sync ended."
  (let ((store (nnmatrix-session-store session)))
    (when (and (nnmatrix-store-live-p store) (nnmatrix-session-pos session))
      (nnmatrix-store-set-meta store "pos" (nnmatrix-sync--position session)))))

(defun nnmatrix-sync--position (session)
  "Return SESSION's position as the store keeps it, with its protocol."
  (format "%s:%s" (nnmatrix-session-protocol session) (nnmatrix-session-pos session)))

(defun nnmatrix-sync--stored-position (session)
  "Return the position SESSION's store has for its protocol, or nil."
  (when-let* ((position (nnmatrix-store-meta (nnmatrix-session-store session) "pos"))
              (prefix (format "%s:" (nnmatrix-session-protocol session)))
              ((string-prefix-p prefix position)))
    (string-remove-prefix prefix position)))

(defun nnmatrix-sync--store-positions ()
  "Store where every session's last sync ended.  For `kill-emacs-hook'."
  (pcase-dolist (`(,_ . ,session) nnmatrix-sessions)
    (ignore-errors (nnmatrix-sync--store-position session))))

(add-hook 'kill-emacs-hook #'nnmatrix-sync--store-positions)

;;;; Syncing

(defun nnmatrix-sync (session)
  "Ask SESSION's homeserver for news, unless that is being done.
Each response is followed by the next request."
  (when (and (nnmatrix-session-connected-p session)
             (not (process-live-p (nnmatrix-session-process session))))
    (when (timerp (nnmatrix-session-timer session))
      (cancel-timer (nnmatrix-session-timer session))
      (setf (nnmatrix-session-timer session) nil))
    (condition-case err
        (setf (nnmatrix-session-process session)
              (if (nnmatrix-session-protocol session)
                  (nnmatrix-sync--request session)
                (nnmatrix-sync--choose-protocol session)))
      ;; The proxy has stopped.
      (nnmatrix-proxy-not-running (nnmatrix-sync--retry session (error-message-string err))))))

(defun nnmatrix-sync--choose-protocol (session)
  "Find out how to sync SESSION, then do; return the request's process."
  (nnmatrix-api session "versions" :version nil :timeout 30
    :then (lambda (answer)
            (let ((features (nnmatrix-get answer 'unstable_features)))
              (setf (nnmatrix-session-protocol session)
                    (pcase nnmatrix-sync-protocol
                      ('auto (if (and (eq t (alist-get 'org.matrix.simplified_msc3575 features))
                                      (eq t (alist-get 'io.github.bhwdev.nnmatrix.e2ee.sss features)))
                                 'sss
                               'v3))
                      (protocol protocol))
                    (nnmatrix-session-pos session) (nnmatrix-sync--stored-position session)
                    (nnmatrix-session-process session) nil))
            (nnmatrix-sync session))
    :else (apply-partially #'nnmatrix-sync--failed session)))

(defun nnmatrix-sync--request (session)
  "Send SESSION's next request to sync; return its process."
  (let ((pos (nnmatrix-session-pos session)))
    (apply #'nnmatrix-api session
           (append (nnmatrix-codec-request (nnmatrix-session-protocol session) pos
                                           (* 1000 nnmatrix-sync-wait)
                                           (nnmatrix-session-range-end session))
                   (list :timeout (if pos (+ 30 nnmatrix-sync-wait) 180)
                         :then (apply-partially #'nnmatrix-sync--succeeded session)
                         :else (apply-partially #'nnmatrix-sync--failed session))))))

(defun nnmatrix-sync--succeeded (session answer)
  "Store ANSWER to a request of SESSION to sync, and sync on."
  (setf (nnmatrix-session-process session) nil)
  (when (nnmatrix-session-connected-p session)
    (let* ((first-p (not (nnmatrix-session-has-synced-p session)))
           (again-p (or first-p (nnmatrix-session-error session)))
           (response (nnmatrix-codec-response (nnmatrix-session-protocol session) answer)))
      (when (stringp (plist-get response :pos))
        (setf (nnmatrix-session-pos session) (plist-get response :pos)))
      (setf (nnmatrix-session-retry-delay session) 0
            (nnmatrix-session-error session) nil
            (nnmatrix-session-has-synced-p session) t)
      (unwind-protect
          (progn
            (nnmatrix-sync--ingest session response)
            (when first-p
              (dolist (room-id (nnmatrix-store-stale-rooms (nnmatrix-session-store session)))
                (nnmatrix-sync--fill session room-id))
              (nnmatrix-sync--fetch-push-rules session)
              (nnmatrix-sync--decrypt-again session)
              (nnmatrix-sync--check-device session))
            (when again-p
              (nnmatrix-fetch-awaited-media session))
            (nnmatrix-send-receipts session)
            (nnmatrix-sync--changed session))
        ;; Widen the list until it covers every room.
        (when-let* ((count (plist-get response :count))
                    ((> count (1+ (nnmatrix-session-range-end session)))))
          (setf (nnmatrix-session-range-end session) (+ count 99)))
        (nnmatrix-sync session)))))

(defun nnmatrix-sync--ingest (session response)
  "Put RESPONSE into SESSION's store, and fetch what is missing.
If that fails, put in what can be: the same response would only fail
again."
  (pcase-let* (((map :rooms :account-data :room-account-data :receipts) response)
               (store (nnmatrix-session-store session))
               (position (nnmatrix-sync--position session)))
    ;; A response without news is not worth a write.
    (when (or rooms room-account-data receipts (> (length account-data) 0))
      (dolist (room-id
               (condition-case err
                   (nnmatrix-store-ingest store (plist-put (copy-sequence response) :pos position))
                 (error
                  (message "Nnmatrix: Storing a sync failed (%s); trying by room"
                           (error-message-string err))
                  (append
                   (cl-loop for room in rooms
                            append (condition-case err
                                       (nnmatrix-store-ingest store `(:rooms (,room)))
                                     (error
                                      (message "Nnmatrix: Events of %s lost: %s" (plist-get room :id)
                                               (error-message-string err))
                                      nil)))
                   (with-demoted-errors "Nnmatrix: Read state lost: %S"
                     (nnmatrix-store-ingest
                      store `( :pos ,position :account-data ,account-data
                               :room-account-data ,room-account-data :receipts ,receipts)))))))
        (nnmatrix-sync--fill session room-id)))))

(defun nnmatrix-sync--changed (session)
  "Tell `nnmatrix-sync-functions' if SESSION's store has changed."
  (when (nnmatrix-store-changed (nnmatrix-session-store session))
    (run-hook-wrapped 'nnmatrix-sync-functions
                      (lambda (function)
                        (with-demoted-errors "Nnmatrix: %S"
                          (funcall function session))
                        nil))))

(defun nnmatrix-sync--failed (session plz-error)
  "Go on after SESSION's request to sync failed with PLZ-ERROR."
  (setf (nnmatrix-session-process session) nil)
  (when (nnmatrix-session-connected-p session)
    (let ((status (nnmatrix-error-status plz-error))
          (code (nnmatrix-get (nnmatrix-error-body plz-error) 'errcode))
          (text (nnmatrix-error-text plz-error)))
      (cond
       ((equal code "M_UNKNOWN_POS")
        ;; The homeserver has forgotten the connection.  A new one sends
        ;; the rooms again; those with events missing between are filled.
        (setf (nnmatrix-session-pos session) nil)
        (nnmatrix-sync session))
       ((and (eq (nnmatrix-session-protocol session) 'sss)
             (or (eql status 404) (equal code "M_UNRECOGNIZED")))
        (setf (nnmatrix-session-protocol session) 'v3
              (nnmatrix-session-pos session) (nnmatrix-sync--stored-position session))
        (nnmatrix-sync session))
       ((or (equal code "M_UNKNOWN_TOKEN") (eql status 401))
        (nnmatrix-disconnect (nnmatrix-session-user-id session))
        (setf (nnmatrix-session-error session) text)
        (display-warning 'nnmatrix (format "%s has been logged out (%s).  M-x nnmatrix-login logs in again."
                                           (nnmatrix-session-user-id session) text)))
       (t (nnmatrix-sync--retry session text))))))

(defun nnmatrix-sync--retry (session reason)
  "Sync SESSION again later, as it failed for REASON.
Later each time, up to a minute."
  (let ((delay (nnmatrix-session-retry-delay session)))
    (setf (nnmatrix-session-error session) reason
          (nnmatrix-session-retry-delay session)
          (min nnmatrix-sync--max-retry-delay (max 1 (* 2 delay)))
          (nnmatrix-session-timer session)
          (run-at-time (max 0.1 delay) nil #'nnmatrix-sync session))))

(defvar nnmatrix-sync--checked nil
  "IDs of the users whose device has been checked in this Emacs session.")

(defun nnmatrix-sync--check-device (session)
  "Once, when Emacs is idle, say if SESSION's device is not verified."
  (let ((user-id (nnmatrix-session-user-id session)))
    (unless (or noninteractive (member user-id nnmatrix-sync--checked))
      (push user-id nnmatrix-sync--checked)
      (run-with-idle-timer 2 nil #'nnmatrix-recovery-check session))))

(defun nnmatrix-sync--decrypt-again (session)
  "Ask again for SESSION's messages that could not be decrypted.
The proxy tells of keys that arrive, but only for messages it has
handed out since it started."
  (let ((store (nnmatrix-session-store session)))
    (pcase-dolist (`(,room-id . ,event-id) (nnmatrix-store-undecrypted store))
      (nnmatrix-api session (format "rooms/%s/event/%s" (url-hexify-string room-id)
                                    (url-hexify-string event-id))
        :queue (nnmatrix-session-queue session)
        :then (lambda (event)
                (when (and (nnmatrix-store-live-p store) (not (nnmatrix-event-undecrypted-p event))
                           (equal event-id (alist-get 'event_id event)) (alist-get 'content event))
                  (nnmatrix-store-decrypted store event)
                  (nnmatrix-sync--changed session)))
        :else #'ignore))))

;;;; Missing and older events

(cl-defun nnmatrix-sync--messages (session room-id &key from then else)
  "Fetch a page of ROOM-ID's events on SESSION, back from the token FROM.
Without FROM, from the newest.  Call THEN with the events, oldest
first, the state that names their senders, and the token of the
page before, or nil if there is none.  Return the process.
Without THEN, wait, and return these as a list."
  (let* ((arguments `(,(format "rooms/%s/messages" (url-hexify-string room-id))
                      :params (("dir" "b") ("limit" ,(number-to-string nnmatrix-sync--page))
                               ,@(and from `(("from" ,from)))
                               ("filter" "{\"lazy_load_members\":true}"))))
         (read (lambda (answer)
                 (let ((chunk (nreverse (append (nnmatrix-get answer 'chunk) nil))))
                   (list chunk (append (nnmatrix-get answer 'state) nil)
                         ;; A page without events is the last, whatever it says.
                         (and chunk (nnmatrix-get answer 'end)))))))
    (if then
        (apply #'nnmatrix-api session
               (append arguments
                       (list :queue (nnmatrix-session-queue session)
                             :then (lambda (answer) (apply then (funcall read answer))) :else else)))
      (funcall read (apply #'nnmatrix-api-wait session arguments)))))

(defun nnmatrix-sync--fill (session room-id)
  "Fetch the newest events of ROOM-ID on SESSION, back to one that is stored.
If that is being done, do it again afterwards, for those since."
  (if-let* ((filling (assoc room-id (nnmatrix-session-filling session))))
      (setcdr filling t)
    (push (list room-id) (nnmatrix-session-filling session))
    (nnmatrix-sync--fill-page session room-id nil nil nil)))

(defun nnmatrix-sync--fill-page (session room-id from events state)
  "Fetch the page of ROOM-ID on SESSION that ends at FROM.
EVENTS and STATE are those of the pages after it.  For
`nnmatrix-sync--fill'."
  (nnmatrix-sync--messages
   session room-id :from from
   :then (lambda (chunk members token)
           (let ((store (nnmatrix-session-store session))
                 (events (append chunk events))
                 (state (append members state)))
             (when (nnmatrix-store-live-p store)
               (if (and token (not (nnmatrix-store-reaches-p store chunk))
                        (< (length events) nnmatrix-sync--fill-limit))
                   (nnmatrix-sync--fill-page session room-id token events state)
                 (nnmatrix-sync--filled session room-id events state token)))))
   :else (lambda (plz-error)
           (let ((status (nnmatrix-error-status plz-error)))
             (if (memql status '(403 404))
                 ;; Not in the room any more.
                 (nnmatrix-sync--filled session room-id events state from)
               ;; It stays marked as stale: the next connection tries again.
               (nnmatrix-sync--forget-filling session room-id)
               (when (nnmatrix-session-connected-p session)
                 (run-at-time 60 nil #'nnmatrix-sync--fill-again session room-id)))))))

(defun nnmatrix-sync--fill-again (session room-id)
  "Fill ROOM-ID on SESSION if that still has to be done."
  (when (and (nnmatrix-session-connected-p session)
             (nnmatrix-store-live-p (nnmatrix-session-store session))
             (member room-id (nnmatrix-store-stale-rooms (nnmatrix-session-store session))))
    (nnmatrix-sync--fill session room-id)))

(defun nnmatrix-sync--forget-filling (session room-id)
  "Note that ROOM-ID is not being filled on SESSION."
  (setf (nnmatrix-session-filling session)
        (assoc-delete-all room-id (nnmatrix-session-filling session))))

(defun nnmatrix-sync--filled (session room-id events state token)
  "Store EVENTS, the newest of ROOM-ID on SESSION, with STATE.
TOKEN is of the page before them.  Fetch those sent since, if any."
  (let ((again (cdr (assoc room-id (nnmatrix-session-filling session))))
        (store (nnmatrix-session-store session)))
    (nnmatrix-sync--forget-filling session room-id)
    (nnmatrix-store-fill store room-id events token state again)
    (when again
      (nnmatrix-sync--fill session room-id))
    (nnmatrix-sync--changed session)))

(defun nnmatrix-fetch-older (session room-id &optional event-id)
  "Fetch a page of ROOM-ID's events missing before EVENT-ID on SESSION, and wait.
Return how many messages that brought, or nil if none are missing."
  (let ((store (nnmatrix-session-store session)))
    (pcase (nnmatrix-store-gap store room-id event-id)
      (`(,gap ,token ,first)
       (cl-flet ((look-up ()
                   ;; The token of the place before an event we have.
                   (nnmatrix-get
                    (nnmatrix-api-wait session (format "rooms/%s/context/%s" (url-hexify-string room-id)
                                                       (url-hexify-string first))
                      :params '(("limit" "0")))
                    'start)))
         (pcase-let ((`(,events ,state ,end)
                      (condition-case err
                          (nnmatrix-sync--messages session room-id :from (or token (look-up)))
                        (nnmatrix-error
                         ;; The homeserver may have forgotten the token.
                         (if (and token (memql (nnmatrix-error-status (nth 2 err)) '(400 404)))
                             (nnmatrix-sync--messages session room-id :from (look-up))
                           (signal (car err) (cdr err)))))))
           (prog1 (nnmatrix-store-add-older store room-id gap events end state)
             (nnmatrix-sync--changed session))))))))

;;;; Push rules

(defun nnmatrix-sync--fetch-push-rules (session)
  "Fetch the push rules of SESSION's user into its store.
Once a connection: a homeserver may leave them out of sliding sync's
account data, and a store made by an older nnmatrix lacks them."
  (let ((store (nnmatrix-session-store session)))
    (nnmatrix-api session "pushrules/" :queue (nnmatrix-session-queue session)
      :then (lambda (answer)
              (when (and (nnmatrix-store-live-p store)
                         (nnmatrix-store-set-push-rules store answer))
                (nnmatrix-sync--changed session)))
      ;; Tried again at the next connection; meanwhile the stored ones hold.
      :else #'ignore)))

;;;; Receipts

(defun nnmatrix-send-receipts (session)
  "Send the receipts SESSION's store has for sending, if it is connected."
  (when (and (nnmatrix-session-connected-p session) (nnmatrix-session-has-synced-p session))
    (pcase-dolist (`(,room-id . ,event-id) (nnmatrix-store-receipts (nnmatrix-session-store session)))
      (unless (member room-id (nnmatrix-session-sending session))
        (push room-id (nnmatrix-session-sending session))
        (nnmatrix-api session (format "rooms/%s/read_markers" (url-hexify-string room-id))
          :method 'post :queue (nnmatrix-session-queue session)
          :data `((m.fully_read . ,event-id)
                  (,(if (eq nnmatrix-read-receipts 'private) 'm.read.private 'm.read) . ,event-id))
          :then (lambda (_)
                  (nnmatrix-sync--receipt-done session room-id event-id))
          :else (lambda (plz-error)
                  (if (memql (nnmatrix-error-status plz-error) '(400 403 404))
                      ;; It will not be taken later either.
                      (nnmatrix-sync--receipt-done session room-id event-id)
                    (setf (nnmatrix-session-sending session)
                          (delete room-id (nnmatrix-session-sending session))))))))))

(defun nnmatrix-sync--receipt-done (session room-id event-id)
  "Note that the receipt for EVENT-ID in ROOM-ID of SESSION is done with."
  (setf (nnmatrix-session-sending session) (delete room-id (nnmatrix-session-sending session)))
  (let ((store (nnmatrix-session-store session)))
    (when (nnmatrix-store-live-p store)
      (nnmatrix-store-receipt-sent store room-id event-id))))

(provide 'nnmatrix-sync)

;;; nnmatrix-sync.el ends here
