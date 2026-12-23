;;; nnmatrix-post.el --- Sending Matrix messages from Gnus  -*- lexical-binding: t; -*-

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

;; Drafts are `message-mode' buffers, as for news: a followup answers a
;; message, and a post to a group asks for the room.  The header
;; X-Matrix-Room says where it goes.  What is written is Org; attachments
;; are sent as messages of their own.  An article of one's own can be edited
;; and redacted, which Gnus calls superseding and cancelling.
;;
;; All of this is off until `nnmatrix-sending' is turned on.

;;; Code:

(require 'cl-lib)
(require 'gnus)
(require 'gnus-msg)
(require 'gnus-sum)
(require 'message)
(require 'mm-decode)
(require 'xml)

(require 'nnmatrix-api)
(require 'nnmatrix-event)
(require 'nnmatrix-store)
(require 'nnmatrix-sync)

(declare-function nnmatrix--session "nnmatrix")
(declare-function nnmatrix--summary-message "nnmatrix")
(declare-function emoji--init "emoji" (&optional force inhibit-adjust))
(declare-function image-size "image.c" (spec &optional pixels frame)) ; Not without images.
(declare-function org-export-string-as "ox")
(declare-function org-export-data "ox")
(declare-function org-element-property "org-element")
(defvar nnmatrix--servers)
(defvar emoji--all-bases)
(defvar org-inhibit-startup)
(defvar org-mode-hook)
(defvar org-export-with-smart-quotes)

(defcustom nnmatrix-sending nil
  "Whether messages can be sent to rooms from Gnus.
Nil by default: a followup is easily mistaken for private mail."
  :type 'boolean
  :group 'nnmatrix)

(defcustom nnmatrix-plain-networks '("telegram")
  "Networks whose rooms are sent plain text only, by their groups' names.
Some bridges spoil formatting.  See `nnmatrix-networks'."
  :type '(repeat string)
  :group 'nnmatrix)

(defcustom nnmatrix-quick-reactions '("👍" "❤️" "😂" "🎉" "😮" "😢" "👀" "✅" "🙏")
  "Reactions `nnmatrix-summary-react' offers under the keys 1 to 9, in order.
Any after the ninth are not offered; 0 asks for any other emoji."
  :type '(repeat string)
  :group 'nnmatrix)

(defcustom nnmatrix-offer-room-function #'always
  "Function that says whether a room is offered when one is asked for.
It is called with the room as a plist, with what
`nnmatrix-group-rules' describes, and :latest, the time of its last
message in milliseconds, or nil."
  :type 'function
  :group 'nnmatrix)

;;;; What is sent

(defun nnmatrix-post--quotes (text)
  "Return the Org TEXT with its lines that begin with > as quote blocks."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (while (re-search-forward (rx bol ">" (* nonl) (* "\n>" (* nonl))) nil t)
      (let ((quoted (save-match-data
                      (replace-regexp-in-string (rx bol ">" (? " ")) "" (match-string 0)))))
        (replace-match (concat "#+begin_quote\n" quoted "\n#+end_quote") t t)))
    (buffer-string)))

(defun nnmatrix-post--mentions (text members)
  "Return TEXT with @NAME of any of MEMBERS as an Org link to the user.
MEMBERS are (NAME . USER-ID) conses."
  (let ((members (sort (cl-remove-if (lambda (member) (string-blank-p (or (car member) ""))) members)
                       (lambda (a b) (> (length (car a)) (length (car b)))))))
    (if (null members)
        text
      (replace-regexp-in-string
       (concat "\\(^\\|[[:space:](]\\)@" (regexp-opt (mapcar #'car members) t) "\\_>")
       (lambda (match)
         (save-match-data
           (string-match "@\\(\\(?:.\\|\n\\)*\\)" match)
           (let ((name (match-string 1 match)))
             (concat (substring match 0 (match-beginning 0))
                     (format "[[https://matrix.to/#/%s][%s]]" (cdr (assoc name members)) name)))))
       text t t))))

(defun nnmatrix-post--src-block (block _contents info)
  "Export the Org source BLOCK as Matrix clients highlight it.  INFO is Org's."
  (ignore info)
  (format "<pre><code class=\"language-%s\">%s</code></pre>"
          (xml-escape-string (or (org-element-property :language block) "text"))
          (xml-escape-string (string-trim-right (or (org-element-property :value block) "")))))

(defun nnmatrix-post--html (org)
  "Return the Org text ORG as HTML, or nil if that says no more than the text."
  (require 'ox-html)
  (let* ((org-mode-hook nil) (org-inhibit-startup t) (org-export-with-smart-quotes nil)
         (html (string-trim
                (cl-letf (((symbol-function 'org-html-src-block) #'nnmatrix-post--src-block))
                  (org-export-string-as
                   org 'html t
                   '( :with-toc nil :section-numbers nil :with-sub-superscript nil
                      :with-broken-links t :preserve-breaks t :with-special-strings nil
                      :with-entities nil :html-inline-images nil :time-stamp-file nil)))))
         ;; Every line ends in a break, the last of a paragraph too.
         (html (replace-regexp-in-string (rx "<p>\n") "<p>"
                                         (replace-regexp-in-string
                                          (rx (* blank) (or "<br>" "<br />") (* "\n") "</p>") "</p>" html)))
         (plain (replace-regexp-in-string
                 (rx (* blank) (or "<br>" "<br />") (* (in "\n\t "))) "\n"
                 (string-trim (string-remove-suffix "</p>" (string-remove-prefix "<p>" html))))))
    (unless (equal (string-trim plain)
                   (string-trim (replace-regexp-in-string
                                 ">" "&gt;" (replace-regexp-in-string
                                             "<" "&lt;" (replace-regexp-in-string "&" "&amp;" org)))))
      html)))

(defun nnmatrix-post--mentioned (html body also)
  "Return the m.mentions of a message: of the users HTML links to, and ALSO.
And of the room, if BODY has @room."
  (let ((ids also) (start 0))
    (while (and html (string-match (rx "https://matrix.to/#/" (group (or "@" "%40") (+ (not (in "\"'<>?/ ")))))
                                   html start))
      (setq start (match-end 0))
      (push (url-unhex-string (match-string 1 html)) ids))
    `((user_ids . ,(vconcat (delete-dups (nreverse ids))))
      ,@(and (string-match-p (rx (or bos (not (in "a-zA-Z0-9_"))) "@room" (or eos (not (in "a-zA-Z0-9_"))))
                             body)
             '((room . t))))))

(defun nnmatrix-post--relation (store parent room-id)
  "Return (RELATES-TO . USER-IDS) for an answer in ROOM-ID to PARENT, its event ID.
RELATES-TO is nil if PARENT is the latest message of the room in
STORE and in no thread: the answer then follows it anyway.  USER-IDS
are to be notified."
  (when-let* ((message (and parent (nnmatrix-store-message store parent)))
              ((equal room-id (nnmatrix-message-room-id message))))
    (let* ((thread (nnmatrix-message-thread message))
           (author (nnmatrix-message-sender message))
           (others (remove (nnmatrix-store-user-id store) (list author))))
      (cond
       (thread
        (let ((latest (nnmatrix-store-latest-in-thread store thread)))
          (cons `((rel_type . "m.thread") (event_id . ,thread)
                  ;; For clients without threads; a reply in earnest if it
                  ;; answers another than the latest.
                  (is_falling_back . ,(if (equal latest parent) t :false))
                  (m.in_reply_to (event_id . ,parent)))
                (and (not (equal latest parent)) others))))
       ((equal parent (nnmatrix-store-latest store room-id t)) nil)
       (t (cons `((m.in_reply_to (event_id . ,parent))) others))))))

(defun nnmatrix-post--content (store room text)
  "Return the content of the message TEXT, in Org, to ROOM of STORE."
  (let* ((html (unless (member (plist-get room :network) nnmatrix-plain-networks)
                 (nnmatrix-post--html
                  (nnmatrix-post--mentions (nnmatrix-post--quotes text)
                                           (nnmatrix-store-members store (plist-get room :id)))))))
    `((msgtype . "m.text") (body . ,text)
      ,@(and html `((format . "org.matrix.custom.html") (formatted_body . ,html))))))

;;;; Taking a draft apart

(defun nnmatrix-post--text (handle)
  "Return the text of the part HANDLE, without a signature."
  (let* ((charset (mail-content-type-get (mm-handle-type handle) 'charset))
         (text (mm-decode-string (mm-get-part handle) (or charset "utf-8")))
         (text (string-replace "\r\n" "\n" text)))
    (string-trim (if (string-match "\\(?:\\`\\|\n\\)-- \n" text)
                     (substring text 0 (match-beginning 0))
                   text))))

(defun nnmatrix-post--parts (handles)
  "Return (TEXT . FILES) of HANDLES, a message taken apart.
FILES are plists of :name, :type and :data."
  (let ((text nil) (files nil))
    (cl-labels
        ((collect (handle)
           (if (stringp (car handle))
               (if (equal (car handle) "multipart/alternative")
                   ;; The same, told several times: the plain one, if any.
                   (collect (or (cl-find "text/plain" (cdr handle) :test #'equal
                                         :key (lambda (part)
                                                (and (bufferp (car part)) (mm-handle-media-type part))))
                                (cadr handle)))
                 (mapc #'collect (cdr handle)))
             (let ((name (or (mail-content-type-get (mm-handle-disposition handle) 'filename)
                             (mail-content-type-get (mm-handle-type handle) 'name)))
                   (type (mm-handle-media-type handle)))
               (if (and (string-prefix-p "text/" type) (not name)
                        (not (equal (car (mm-handle-disposition handle)) "attachment")))
                   (setq text (string-trim (concat text "\n\n" (nnmatrix-post--text handle))))
                 (push (list :name (file-name-nondirectory (or name "file")) :type type
                             :data (mm-get-part handle))
                       files))))))
      (collect handles))
    (cons (and text (not (string-blank-p text)) text) (nreverse files))))

(defun nnmatrix-post--header (name)
  "Return the header NAME of the article in the current buffer, decoded, or nil."
  (save-excursion
    (save-restriction
      (message-narrow-to-head)
      (when-let* ((value (mail-fetch-field name)))
        (mail-decode-encoded-word-string value)))))

(defun nnmatrix-post--room-id (header)
  "Return the room ID that HEADER, of X-Matrix-Room, names, or nil."
  (and header
       (string-match (rx (group "!" (+ (not (in " ()")))) (? ")") (* blank) eos) header)
       (match-string 1 header)))

(defun nnmatrix-post--last-id (header)
  "Return the event ID of the last Message-ID in HEADER, or nil."
  (when-let* ((id (and header (car (last (split-string header "[ \t\n]+" t))))))
    (nnmatrix-event-from-message-id id)))

;;;; Sending

(defvar-local nnmatrix-post--transaction nil
  "The transaction ID of a draft.
The homeserver takes each one once: sending the draft again after an
error cannot say the same twice.")

(defun nnmatrix-post--fail (format-string &rest args)
  "Signal that nothing was sent, for the reason FORMAT-STRING with ARGS."
  (signal 'nnmatrix-error (list (apply #'format format-string args) nil)))

(defun nnmatrix-post (session)
  "Do what the article in the current buffer says, on SESSION.
Send it, or edit or redact another.  Return non-nil, or signal an
`nnmatrix-error'."
  (unless nnmatrix-sending
    (nnmatrix-post--fail "sending is off; `nnmatrix-sending' turns it on"))
  (unless (and (nnmatrix-session-connected-p session) (nnmatrix-session-has-synced-p session))
    (nnmatrix-post--fail "not connected"))
  (let ((control (nnmatrix-post--header "control"))
        (supersedes (nnmatrix-post--header "supersedes"))
        (transaction (or nnmatrix-post--transaction (nnmatrix--transaction-id session))))
    (cond
     (control
      (unless (string-match (rx bos "cancel" (+ blank) (group "<" (+ nonl) ">")) control)
        (nnmatrix-post--fail "no such control message here: %s" control))
      (nnmatrix-post--redact session (nnmatrix-event-from-message-id (match-string 1 control)) nil))
     (t
      (pcase-let* ((store (nnmatrix-session-store session))
                   (edited (nnmatrix-post--last-id supersedes))
                   (parent (nnmatrix-post--last-id (nnmatrix-post--header "references")))
                   (room-id (if edited (nnmatrix-store-room-of store edited)
                              (or (nnmatrix-post--room-id (nnmatrix-post--header "x-matrix-room"))
                                  (and parent (nnmatrix-store-room-of store parent)))))
                   (room (and room-id (nnmatrix-store-room store room-id)))
                   (handles (mm-dissect-buffer t))
                   (`(,text . ,files) (unwind-protect (nnmatrix-post--parts handles)
                                        (mm-destroy-parts handles))))
        (cond ((and supersedes (null room)) (nnmatrix-post--fail "what it edits is not here"))
              ((null room) (nnmatrix-post--fail "to which room?  Its X-Matrix-Room header should say"))
              ((not (plist-get room :joined)) (nnmatrix-post--fail "you have left %s" (plist-get room :name)))
              ((and (null text) (null files)) (nnmatrix-post--fail "there is nothing to send"))
              ((and edited (or files (null text))) (nnmatrix-post--fail "only text can be edited")))
        (if edited
            (nnmatrix-post--edit session room edited text transaction)
          (when text
            (pcase-let ((content (nnmatrix-post--content store room text))
                        (`(,relation . ,notify) (nnmatrix-post--relation store parent room-id)))
              (nnmatrix-post--send
               session room-id transaction
               `(,@content
                 (m.mentions . ,(nnmatrix-post--mentioned (alist-get 'formatted_body content) text notify))
                 ,@(and relation `((m.relates_to . ,relation)))))))
          (cl-loop for file in files for n from 1
                   do (nnmatrix-post--send-file session room-id file parent
                                                (format "%s-%d" transaction n)))))))
    t))

(defun nnmatrix-post--send (session room-id transaction content &optional type)
  "Send an event of TYPE (a message) with CONTENT to ROOM-ID on SESSION.
As TRANSACTION.  Return its ID."
  (nnmatrix-get (nnmatrix-api-wait session
                  (format "rooms/%s/send/%s/%s" (url-hexify-string room-id)
                          (or type "m.room.message") (url-hexify-string transaction))
                  :method 'put :data content)
                'event_id))

(defun nnmatrix-post--send-file (session room-id file parent transaction)
  "Upload FILE, a plist, and send it to ROOM-ID on SESSION, as TRANSACTION.
In the thread PARENT is in, if any."
  (pcase-let* (((map :name :type :data) file)
               (msgtype (pcase type
                          ((rx bos "image/") "m.image")
                          ((rx bos "video/") "m.video")
                          ((rx bos "audio/") "m.audio")
                          (_ "m.file")))
               (size (and (equal msgtype "m.image") (display-images-p)
                          (ignore-errors (image-size (create-image data nil t) t))))
               (uri (progn
                      (message "Nnmatrix: Sending %s..." name)
                      (nnmatrix-get (nnmatrix-api-wait session "upload" :category "media" :method 'post
                                      :params `(("filename" ,name)) :content-type type
                                      :data data :data-type 'binary :timeout 600)
                                    'content_uri)))
               (store (nnmatrix-session-store session))
               (thread (when-let* ((message (and parent (nnmatrix-store-message store parent))))
                         (nnmatrix-message-thread message))))
    (nnmatrix-post--send
     session room-id transaction
     `((msgtype . ,msgtype) (body . ,name) (filename . ,name) (url . ,uri)
       (info (mimetype . ,type) (size . ,(string-bytes data))
             ,@(and size `((w . ,(round (car size))) (h . ,(round (cdr size))))))
       (m.mentions)
       ,@(and thread
              `((m.relates_to (rel_type . "m.thread") (event_id . ,thread) (is_falling_back . t)
                              (m.in_reply_to
                               (event_id . ,(nnmatrix-store-latest-in-thread store thread))))))))))

(defun nnmatrix-post--own (session event-id)
  "Return the message EVENT-ID of SESSION, or signal that it is not the user's own."
  (let ((message (and event-id (nnmatrix-store-message (nnmatrix-session-store session) event-id))))
    (unless (and message (equal (nnmatrix-message-sender message) (nnmatrix-session-user-id session)))
      (nnmatrix-post--fail "that is not a message of yours"))
    message))

(defun nnmatrix-post--edit (session room event-id text transaction)
  "Change the message EVENT-ID in ROOM on SESSION to TEXT, as TRANSACTION."
  (nnmatrix-post--own session event-id)
  (let* ((content (nnmatrix-post--content (nnmatrix-session-store session) room text))
         (content `(,@content (m.mentions . ,(nnmatrix-post--mentioned
                                              (alist-get 'formatted_body content) text nil)))))
    (nnmatrix-post--send
     session (plist-get room :id) transaction
     `((msgtype . "m.text") (body . ,(concat "* " text))
       ;; Nobody is notified of a correction.
       (m.mentions)
       (m.new_content . ,content)
       (m.relates_to (rel_type . "m.replace") (event_id . ,event-id))))))

(defun nnmatrix-post--redact (session event-id reason)
  "Redact the user's own message EVENT-ID on SESSION, for REASON (or nil)."
  (let ((message (nnmatrix-post--own session event-id)))
    (nnmatrix-api-wait session
      (format "rooms/%s/redact/%s/%s" (url-hexify-string (nnmatrix-message-room-id message))
              (url-hexify-string event-id) (nnmatrix--transaction-id session))
      :method 'put :data (and reason `((reason . ,reason))))
    t))

;;;; Drafts

(defvar nnmatrix-post--room nil
  "The room the next draft is for, a plist, or nil to ask.")

(defvar-local nnmatrix-post--draft-room nil
  "The (STORE . ROOM-ID) a draft was begun for.")

(defun nnmatrix-post--room-annotation (room)
  "Return what to show beside ROOM: its network, and when something was last said."
  (concat "  " (plist-get room :network)
          (if-let* ((latest (plist-get room :latest)))
              (format-time-string "  %F" (/ latest 1000))
            "")))

(defun nnmatrix-post--read-room (store prompt &optional group default)
  "Ask with PROMPT for a room of STORE, of GROUP only if non-nil; return it.
DEFAULT is the ID of the one offered.  All rooms the user is in are
offered, those where nothing has been said yet last, but for those
`nnmatrix-offer-room-function' rejects."
  (let* ((rooms (cl-loop for room in (nnmatrix-store-rooms store)
                         when (and (or (null group) (equal group (plist-get room :group)))
                                   (funcall nnmatrix-offer-room-function room))
                         collect room))
         (labels (make-hash-table :test #'equal))
         (candidates nil) (default-label nil))
    (dolist (room rooms)
      (push room (gethash (plist-get room :name) labels)))
    (dolist (room rooms)
      (let* ((name (plist-get room :name))
             ;; Rooms of the same name are told apart by network, then ID.
             (label (cond ((null (cdr (gethash name labels))) name)
                          ((= 1 (cl-count (plist-get room :network) (gethash name labels)
                                          :key (lambda (other) (plist-get other :network)) :test #'equal))
                           (format "%s (%s)" name (plist-get room :network)))
                          (t (format "%s (%s)" name (plist-get room :id))))))
        (push (cons label room) candidates)
        (when (equal default (plist-get room :id))
          (setq default-label label))))
    (setq candidates (nreverse candidates))
    (cdr (assoc (completing-read
                 (format-prompt prompt default-label)
                 (lambda (string predicate action)
                   (if (eq action 'metadata)
                       ;; The most recent first.
                       `(metadata (category . nnmatrix-room) (display-sort-function . identity)
                                  (annotation-function
                                   . ,(lambda (label)
                                        (nnmatrix-post--room-annotation
                                         (cdr (assoc label candidates))))))
                     (complete-with-action action candidates string predicate)))
                 nil t nil nil default-label)
                candidates))))

(defun nnmatrix-post-setup ()
  "Make a draft of a message to a room ready.  For `gnus-message-setup-hook'."
  (when-let* ((full-name (car-safe gnus-message-group-art))
              ((stringp full-name))
              (method (ignore-errors (gnus-find-method-for-group full-name)))
              ((eq (car-safe method) 'nnmatrix))
              (session (nnmatrix--session (cadr method))))
    (let* ((group (gnus-group-real-name full-name))
           (store (nnmatrix-session-store session))
           (parent (save-restriction
                     (message-narrow-to-headers)
                     (nnmatrix-post--last-id (or (mail-fetch-field "references")
                                                 (and message-reply-headers
                                                      (mail-header-id message-reply-headers))))))
           (room (or nnmatrix-post--room
                     (and parent (nnmatrix-store-room store (nnmatrix-store-room-of store parent)))
                     (nnmatrix-post--read-room store "Message to" group))))
      (setq nnmatrix-post--draft-room (cons store (plist-get room :id))
            ;; Cloned, as all that begins with nn, to the buffer it is sent from.
            nnmatrix-post--transaction (nnmatrix--transaction-id session))
      ;; The checks are for Usenet, where long lines were a nuisance; and the
      ;; first Cancel-Lock would save a password among the user's settings.
      (setq-local message-syntax-checks 'dont-check-for-anything-just-trust-me
                  message-insert-canlock nil
                  message-required-news-headers '(From Newsgroups Subject Date Message-ID)
                  message-this-is-mail nil
                  message-this-is-news t)
      (save-excursion
        ;; No signature: they are not letters.
        (goto-char (point-max))
        (when (re-search-backward message-signature-separator nil t)
          (delete-region (max (save-excursion (message-goto-body) (point))
                              (save-excursion (skip-chars-backward "\n") (point)))
                         (point-max))
          (insert "\n"))
        (save-restriction
          (message-narrow-to-headers)
          ;; A reply by mail to a message in a room is a followup.
          (dolist (header '("To" "Cc" "Bcc" "Gcc" "Reply-To" "Mail-Copies-To"))
            (message-remove-header header))
          (unless (mail-fetch-field "newsgroups")
            (goto-char (point-min))
            (insert "Newsgroups: " group "\n"))
          (when (string-blank-p (or (mail-fetch-field "subject") ""))
            (message-remove-header "Subject")
            (goto-char (point-max))
            ;; Message insists on one; it is not sent.
            (insert "Subject: " (plist-get room :name) "\n"))
          (message-remove-header "X-Matrix-Room")
          (goto-char (point-max))
          (insert (format "X-Matrix-Room: %s (%s)\n" (nnmatrix-event--one-line (plist-get room :name))
                          (plist-get room :id)))))
      (add-hook 'completion-at-point-functions #'nnmatrix-post-complete-mention -10 t)
      (set-buffer-modified-p nil))))

;; First, so that the functions after it can ask `nnmatrix-draft-p'.
(add-hook 'gnus-message-setup-hook #'nnmatrix-post-setup -90)

(defun nnmatrix-draft-p (&optional buffer)
  "Whether BUFFER, by default the current one, is a draft of a message to a room."
  (and (buffer-local-value 'nnmatrix-post--draft-room (or buffer (current-buffer))) t))

(defun nnmatrix-post--cancel-without-lock ()
  "Have no Cancel-Lock made for a Matrix message being cancelled.
For `message-cancel-hook'.  See `nnmatrix-post-setup'."
  (when (nnmatrix-post--last-id (nnmatrix-post--header "control"))
    (setq-local message-insert-canlock nil)))

(add-hook 'message-cancel-hook #'nnmatrix-post--cancel-without-lock)

(defun nnmatrix-post-complete-mention ()
  "Complete the @NAME before point to a member of the draft's room."
  (when-let* ((place nnmatrix-post--draft-room)
              ((nnmatrix-store-live-p (car place)))
              (start (save-excursion
                       (and (re-search-backward (rx (or bol blank "(") (group "@") (* (not (in "@\n"))))
                                                (line-beginning-position) t)
                            (match-end 1)))))
    (list start (point)
          (cons "room" (mapcar #'car (nnmatrix-store-members (car place) (cdr place))))
          :exclusive 'no)))

;;;; Commands

(defun nnmatrix-open-session ()
  "Return the session of an open server, asking if there are several."
  (let ((sessions (delete-dups (mapcar #'cdr nnmatrix--servers))))
    (cond ((null sessions) (user-error "Nnmatrix: No server is open; start Gnus first"))
          ((null (cdr sessions)) (car sessions))
          (t (nnmatrix-session (completing-read "Account: " (mapcar #'nnmatrix-session-user-id sessions)
                                                nil t))))))

(defun nnmatrix-read-room (prompt)
  "Ask with PROMPT for one of the rooms the user is in; return (SESSION . ROOM).
ROOM is a plist; see `nnmatrix-store-room'."
  (let ((session (nnmatrix-open-session)))
    (cons session (nnmatrix-post--read-room (nnmatrix-session-store session) prompt))))

;;;###autoload
(defun nnmatrix-compose (&optional session room)
  "Write a message to a room, chosen among all of them.
From Lisp, to ROOM of SESSION, as `nnmatrix-read-room' returns them."
  (interactive)
  (let* ((choice (if room (cons session room) (nnmatrix-read-room "Message to")))
         (session (car choice))
         (room (cdr choice))
         (server (car (rassq session nnmatrix--servers)))
         (group (gnus-group-full-name (plist-get room :group)
                                      (gnus-server-to-method (concat "nnmatrix:" server))))
         (gnus-newsgroup-name group)
         (nnmatrix-post--room room))
    (gnus-post-news 'post group)))

(defun nnmatrix-post--require-sending ()
  "Signal an error unless sending is on."
  (unless nnmatrix-sending
    (user-error "Nnmatrix: Sending is off; `nnmatrix-sending' turns it on")))

(defun nnmatrix-summary-edit ()
  "Edit your own message at point."
  (interactive)
  (nnmatrix-post--require-sending)
  (pcase-let* ((`(,session . ,message) (nnmatrix--summary-message))
               (event-id (nnmatrix-message-event-id message))
               (`(,content . ,_) (nnmatrix-store-edited (nnmatrix-session-store session) message)))
    (condition-case err
        (nnmatrix-post--own session event-id)
      (nnmatrix-error (user-error "Nnmatrix: %s" (cadr err))))
    (gnus-summary-followup nil)
    (save-restriction
      (message-narrow-to-headers)
      (message-remove-header "References")
      (goto-char (point-max))
      (insert "Supersedes: " (nnmatrix-event-message-id event-id) "\n"))
    (message-goto-body)
    (delete-region (point) (point-max))
    (insert (nnmatrix-event-text (nnmatrix-message-type message) content))
    (set-buffer-modified-p nil)))

(defun nnmatrix-summary-redact (reason)
  "Redact your own message at point, for REASON, which may be empty."
  (interactive (progn (nnmatrix-post--require-sending)
                      (list (read-string "Redact this message, for everybody.  Reason (or none): "))))
  (nnmatrix-post--require-sending)
  (save-current-buffer
    (pcase-let ((`(,session . ,message) (nnmatrix--summary-message)))
      (condition-case err
          (nnmatrix-post--redact session (nnmatrix-message-event-id message)
                                 (and (not (string-blank-p reason)) reason))
        (nnmatrix-error (user-error "Nnmatrix: %s" (cadr err))))
      (message "Nnmatrix: Redacted"))))

(defvar nnmatrix-reaction-history nil
  "Names of the emoji chosen with `nnmatrix-post--read-emoji'.")

(defun nnmatrix-post--read-emoji (prompt)
  "Ask with PROMPT for an emoji by its name, with completion; return it.
An emoji itself, pasted say, will do as well."
  (require 'emoji)
  (emoji--init)
  (let* ((names emoji--all-bases)
         (annotate (lambda (candidates)
                     (mapcar (lambda (name) (list name (concat (gethash name names) "\t") ""))
                             candidates)))
         (answer (completing-read
                  prompt
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        `(metadata (affixation-function . ,annotate))
                      (complete-with-action action names string predicate)))
                  nil
                  ;; No part of a name, which would be sent as it is.
                  (lambda (input)
                    (or (gethash input names) (string-match-p "[[:nonascii:]]" input)))
                  nil 'nnmatrix-reaction-history)))
    (gethash answer names answer)))

(defun nnmatrix-post--read-reaction ()
  "Ask for a reaction: a key for one of `nnmatrix-quick-reactions', or any emoji."
  (let* ((quick (seq-map-indexed (lambda (reaction index) (list (+ ?1 index) reaction))
                                 (seq-take nnmatrix-quick-reactions 9)))
         (choice (read-multiple-choice "React with" (append quick '((?0 "other"))))))
    (if (eq ?0 (car choice))
        (nnmatrix-post--read-emoji "React with: ")
      (cadr choice))))

(defun nnmatrix-summary-react (reaction)
  "React with REACTION, an emoji, to the message at point.
The keys 1 to 9 choose one of `nnmatrix-quick-reactions', and 0 asks for
any other by name."
  (interactive (progn (nnmatrix-post--require-sending)
                      (list (nnmatrix-post--read-reaction))))
  (nnmatrix-post--require-sending)
  (when (string-blank-p reaction)
    (user-error "Nnmatrix: With what?"))
  (save-current-buffer
    (pcase-let ((`(,session . ,message) (nnmatrix--summary-message)))
      (condition-case err
          (nnmatrix-post--send session (nnmatrix-message-room-id message)
                               (nnmatrix--transaction-id session)
                               `((m.relates_to (rel_type . "m.annotation")
                                               (event_id . ,(nnmatrix-message-event-id message))
                                               (key . ,reaction)))
                               "m.reaction")
        (nnmatrix-error (user-error "Nnmatrix: %s" (cadr err))))
      (message "Nnmatrix: Reacted with %s" reaction))))

(provide 'nnmatrix-post)

;;; nnmatrix-post.el ends here
