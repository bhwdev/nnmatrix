;;; nnmatrix-api.el --- Matrix requests through the E2EE proxy  -*- lexical-binding: t; -*-

;; Copyright (C) 2022-2023  Free Software Foundation, Inc.
;; Copyright (C) 2026  Ben H. W.

;; Author: Ben H. W. <foss@bhw.name>
;; Maintainer: Ben H. W. <foss@bhw.name>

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

;; Sessions, and requests to their homeservers.  Every request goes through
;; the end-to-end encryption proxy (see `nnmatrix-e2ee'), which learns the
;; homeserver from the path.
;;
;; The request function began as Ement.el's, by Adam Porter.

;;; Code:

(require 'cl-lib)
(require 'plz)
(require 'url-util)

(defgroup nnmatrix nil
  "Read and write Matrix rooms in Gnus."
  :group 'gnus
  :link '(url-link "https://github.com/bhwdev/nnmatrix"))

(cl-defstruct nnmatrix-session
  "A login to a Matrix account."
  user-id homeserver token device-id
  (txn 0 :documentation "Number of the last transaction.")
  (txn-base nil :documentation "Prefix of this Emacs session's transaction IDs.")
  (store nil :documentation "The account's `nnmatrix-store'.")
  (protocol nil :documentation "How it syncs: `sss', `v3', or nil until known.")
  (connected-p nil :documentation "Whether it syncs, or means to.")
  (has-synced-p nil :documentation "Whether a sync has succeeded since it connected.")
  (process nil :documentation "The pending sync request.")
  (pos nil :documentation "Where the last sync ended.")
  (range-end 999 :documentation "The last room sliding sync's list covers.")
  (queue (make-plz-queue :limit 5) :documentation "Queue of requests nobody waits for.")
  (sending nil :documentation "IDs of the rooms a receipt is being sent for.")
  (timer nil :documentation "Timer of the next attempt, after a failed sync.")
  (retry-delay 0 :documentation "Seconds to wait before that attempt.")
  (error nil :documentation "Why the last sync failed, or nil.")
  (connect-timer nil :documentation "Timer that will connect it in a moment, or nil.")
  (awaited nil :documentation "Files to fetch once it syncs, as (MXC . THEN), the last first.")
  (filling nil :documentation "Alist of the rooms whose newest events are being fetched.
The value is non-nil if more have come since."))

(defvar nnmatrix-sessions nil
  "Alist of `nnmatrix-session's, keyed by user ID.
A session in it may be disconnected; see `nnmatrix-session-connected-p'.")

(defvar nnmatrix-user-id-history nil
  "History of user IDs entered.")

(defvar nnmatrix-e2ee--url nil
  "Base URL of the running E2EE proxy, or nil when it is not running.
Set by `nnmatrix-e2ee'.")

(define-error 'nnmatrix-error "Nnmatrix")
(define-error 'nnmatrix-proxy-not-running "Nnmatrix: The E2EE proxy is not running"
  'nnmatrix-error)

;;;; JSON

(defun nnmatrix-json-parse-buffer ()
  "Parse the JSON after point.
Objects are alists, arrays vectors; null is `:null' and false
`:false', so that what is parsed can be encoded again as it was."
  (json-parse-buffer :object-type 'alist :null-object :null :false-object :false))

(defun nnmatrix-json-parse (string)
  "Parse the JSON STRING, as `nnmatrix-json-parse-buffer' does."
  (json-parse-string string :object-type 'alist :null-object :null :false-object :false))

(defun nnmatrix-json-encode (object)
  "Return OBJECT, as `nnmatrix-json-parse' gives them, as a JSON string."
  (decode-coding-string (json-serialize object) 'utf-8))

(defun nnmatrix-get (object &rest keys)
  "Return what is at KEYS, one inside the other, in OBJECT.
That is nil for null, and for anything that is not an object on the way."
  (while (and keys (consp object))
    (setq object (alist-get (pop keys) object)))
  (and (null keys) (not (eq object :null)) object))

;;;; Requests

(defun nnmatrix--base-url (session)
  "Return the base URL of requests to SESSION's homeserver, through the proxy."
  (unless nnmatrix-e2ee--url
    (signal 'nnmatrix-proxy-not-running nil))
  (concat nnmatrix-e2ee--url "/_nnmatrix/hs/"
          (base64url-encode-string (nnmatrix-session-homeserver session) t)))

(cl-defun nnmatrix-api (session endpoint
                                &key then (else #'nnmatrix--api-error) data params
                                (method 'get) (version "v3") (category "client")
                                (content-type "application/json") (data-type 'text)
                                (as #'nnmatrix-json-parse-buffer)
                                (connect-timeout 10) (timeout 60) queue)
  "Make a request to ENDPOINT on SESSION; return its process.
THEN is called with the response, read by AS; ELSE with a
`plz-error'.  DATA is the body: an object, which is encoded, or a
string sent as it is.  PARAMS are the query parameters, lists of
a name and a value.  VERSION may be nil.  With QUEUE, a
`plz-queue', the request waits for its turn there.  The rest is as
for `plz'."
  (declare (indent defun))
  (let ((url (concat (nnmatrix--base-url session)
                     (if version
                         (format "/_matrix/%s/%s/%s" category version endpoint)
                       (format "/_matrix/%s/%s" category endpoint))
                     (and params (concat "?" (url-build-query-string params)))))
        (token (nnmatrix-session-token session)))
    (let ((args (list method url
                      :headers
                      `(("Content-Type" . ,content-type)
                        ;; plz passes headers to curl on standard input, not
                        ;; on the command line, where others could read it.
                        ,@(and token `(("Authorization" . ,(concat "Bearer " token)))))
                      :body (cond ((stringp data) data)
                                  ((or data (memq method '(post put))) (nnmatrix-json-encode data)))
                      :body-type data-type :as as :then (or then #'ignore) :else else
                      :connect-timeout connect-timeout :timeout timeout :noquery t)))
      (if queue
          (plz-run (apply #'plz-queue queue args))
        (apply #'plz args)))))

(defun nnmatrix-error-status (plz-error)
  "Return the HTTP status of PLZ-ERROR, or nil if there was no answer."
  (and (plz-error-p plz-error) (plz-error-response plz-error)
       (plz-response-status (plz-error-response plz-error))))

(defun nnmatrix-error-body (plz-error)
  "Return the parsed body of PLZ-ERROR's response, or nil."
  (when-let* (((plz-error-p plz-error))
              (response (plz-error-response plz-error)))
    (ignore-errors (nnmatrix-json-parse (plz-response-body response)))))

(defun nnmatrix-error-text (plz-error)
  "Return what PLZ-ERROR is about, for people."
  (if (not (plz-error-p plz-error))
      (format "%s" plz-error)
    (or (nnmatrix-get (nnmatrix-error-body plz-error) 'error)
        (and (plz-error-curl-error plz-error)
             (format "%s" (cdr (plz-error-curl-error plz-error))))
        (and (nnmatrix-error-status plz-error)
             (format "HTTP %s" (nnmatrix-error-status plz-error)))
        (plz-error-message plz-error)
        "unknown error")))

(defun nnmatrix--api-error (plz-error)
  "Say that a request failed with PLZ-ERROR."
  (message "Nnmatrix: Request failed: %s" (nnmatrix-error-text plz-error)))

(cl-defun nnmatrix-api-wait (session endpoint &rest args &key (timeout 30) &allow-other-keys)
  "Make a request to ENDPOINT on SESSION, with ARGS, and wait for its response.
Return the response; signal an `nnmatrix-error', with a string and
the `plz-error', if it fails or takes longer than TIMEOUT seconds.
\\[keyboard-quit] gives up.  See `nnmatrix-api' for ARGS."
  (declare (indent defun))
  (let* ((state 'waiting) (value nil)
         (deadline (+ (float-time) timeout 5))
         (process (apply #'nnmatrix-api session endpoint
                         :then (lambda (response) (setq state 'done value response))
                         :else (lambda (err) (setq state 'failed value err))
                         args)))
    (unwind-protect
        (while (and (eq state 'waiting) (< (float-time) deadline))
          (accept-process-output nil 0.05))
      ;; Reached with the request pending on a quit or a timeout only.
      (when (and (eq state 'waiting) (process-live-p process))
        (nnmatrix--kill-request process)))
    (pcase state
      ('done value)
      ('failed (signal 'nnmatrix-error (list (nnmatrix-error-text value) value)))
      (_ (signal 'nnmatrix-error (list "no answer in time" nil))))))

(defun nnmatrix--kill-request (process)
  "Stop the request PROCESS, whose callbacks then do nothing."
  (when (processp process)
    (process-put process :plz-then #'ignore)
    (process-put process :plz-else #'ignore)
    (when (process-live-p process)
      (ignore-errors (delete-process process)))))

(defun nnmatrix--transaction-id (session)
  "Return a transaction ID not used before on SESSION's device."
  (unless (nnmatrix-session-txn-base session)
    (setf (nnmatrix-session-txn-base session)
          (substring (secure-hash 'sha256 (format "%S %S %S" (current-time) (emacs-pid) (random)))
                     0 12)))
  (format "nnmatrix-%s-%d" (nnmatrix-session-txn-base session)
          (cl-incf (nnmatrix-session-txn session))))

(provide 'nnmatrix-api)

;;; nnmatrix-api.el ends here
