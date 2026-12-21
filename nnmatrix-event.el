;;; nnmatrix-event.el --- Matrix events as text and headers  -*- lexical-binding: t; -*-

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

;; What Matrix events say, as Gnus needs it: their text and HTML, what they
;; relate to, and their IDs and senders as Message-IDs and addresses.
;; Nothing here reads or writes anything.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(require 'nnmatrix-api)

(defconst nnmatrix-event-marker 'io.github.bhwdev.nnmatrix.e2ee
  "Key of the E2EE proxy's marker in the `unsigned' data of events.")

(defconst nnmatrix-event-poll-types '("m.poll.start" "org.matrix.msc3381.poll.start")
  "Types of events that start a poll.")

(defconst nnmatrix-event-message-types
  `("m.room.message" "m.sticker" "m.room.encrypted" ,@nnmatrix-event-poll-types)
  "Types of events that are messages to read.")

(defconst nnmatrix-event-media-types '("m.image" "m.video" "m.audio" "m.file")
  "The msgtypes of messages with a file.")

;;;; IDs and addresses

(defun nnmatrix-event--hexify (string)
  "Return STRING with all but the characters of an atom percent-encoded."
  (mapconcat (lambda (byte)
               (if (or (<= ?a byte ?z) (<= ?A byte ?Z) (<= ?0 byte ?9)
                       (memq byte '(?- ?_ ?/ ?+ ?= ?~)))
                   (char-to-string byte)
                 (format "%%%02X" byte)))
             (encode-coding-string string 'utf-8) ""))

(defun nnmatrix-event-message-id (event-id)
  "Return EVENT-ID as a Message-ID."
  (format "<%s@matrix.invalid>" (nnmatrix-event--hexify (string-remove-prefix "$" event-id))))

(defun nnmatrix-event-from-message-id (message-id)
  "Return the event ID MESSAGE-ID stands for, or nil if it is no event's."
  (when (string-match (rx bos (* blank) (? "<") (group (+ (not (in "@<> ")))) "@matrix.invalid"
                          (? ">") (* blank) eos)
                      message-id)
    (concat "$" (decode-coding-string (url-unhex-string (match-string 1 message-id)) 'utf-8))))

(defun nnmatrix-event-address (user-id)
  "Return USER-ID, as in @user:server, as an address that nothing resolves."
  (if (string-match (rx bos "@" (group (* (not (in ":")))) ":" (group (+ anything)) eos) user-id)
      (let ((localpart (match-string 1 user-id)) (server (match-string 2 user-id)))
        (format "%s@%s.matrix.invalid"
                ;; Dots may be in an address, but not at its ends or doubled.
                (if (string-match-p (rx (or (seq bos ".") ".." (seq "." eos))) localpart)
                    (nnmatrix-event--hexify localpart)
                  (mapconcat #'nnmatrix-event--hexify (split-string localpart "\\.") "."))
                (replace-regexp-in-string (rx (not (in "a-zA-Z0-9.-"))) "_" server)))
    (concat (nnmatrix-event--hexify user-id) "@matrix.invalid")))

(defun nnmatrix-event--one-line (string)
  "Return STRING with any run of white space or control characters as one space."
  (string-trim (replace-regexp-in-string (rx (+ (in space cntrl))) " " string)))

(defun nnmatrix-event--encoded-words (string)
  "Return the whole of STRING as RFC 2047 encoded words.
Not by `rfc2047-encode-string', which encodes only the words that
need it: in \"王漢森 (Slack)\" it leaves \"(Slack)\", a comment in an
address."
  (let ((words nil) (chunk "") (size 0))
    (cl-flet ((finish ()
                (push (format "=?utf-8?B?%s?="
                              (base64-encode-string (encode-coding-string chunk 'utf-8) t))
                      words)))
      (seq-doseq (char string)
        (let ((bytes (string-bytes (char-to-string char))))
          ;; An encoded word has at most 75 characters.
          (when (> (+ size bytes) 45)
            (finish)
            (setq chunk "" size 0))
          (setq chunk (concat chunk (char-to-string char))
                size (+ size bytes))))
      (finish))
    (string-join (nreverse words) " ")))

(defun nnmatrix-event-encode-header (string)
  "Return STRING on one line, encoded for a header."
  (let ((string (nnmatrix-event--one-line string)))
    (if (string-match-p (rx bos (* (in " -~")) eos) string)
        ;; What looks like an encoded word would be decoded.
        (string-replace "=?" "= ?" string)
      (nnmatrix-event--encoded-words string))))

(defun nnmatrix-event-from (user-id name)
  "Return the From header of USER-ID, called NAME (or nil)."
  (let ((address (nnmatrix-event-address user-id))
        (name (nnmatrix-event--one-line (or name ""))))
    (cond ((string-empty-p name) address)
          ((string-match-p (rx bos (+ (or (in "a-zA-Z0-9 _-") nonascii)) eos) name)
           (format "%s <%s>" (nnmatrix-event-encode-header name) address))
          (t
           ;; The quotes are encoded with the rest: Gnus decodes a header
           ;; before it takes the name out, and would read "X (Slack)" as X
           ;; with a comment.
           (format "%s <%s>"
                   (nnmatrix-event-encode-header
                    (format "\"%s\"" (replace-regexp-in-string (rx (in "\"\\")) "" name)))
                   address)))))

;;;; Relations

(defun nnmatrix-event-marked-p (event key)
  "Whether the proxy has marked EVENT with KEY."
  (eq t (nnmatrix-get event 'unsigned nnmatrix-event-marker key)))

(defun nnmatrix-event-repairs (event)
  "Return the ID of the event whose text EVENT, made by the proxy, brings, or nil."
  (let ((id (nnmatrix-get event 'unsigned nnmatrix-event-marker 'repairs)))
    (and (stringp id) id)))

(defun nnmatrix-event-encrypted-p (event)
  "Whether EVENT came encrypted."
  (or (nnmatrix-event-marked-p event 'decrypted)
      (nnmatrix-event-marked-p event 'utd)
      (equal (alist-get 'type event) "m.room.encrypted")
      (and (nnmatrix-event-repairs event) t)))

(defun nnmatrix-event-undecrypted-p (event)
  "Whether EVENT could not be decrypted (yet)."
  (or (nnmatrix-event-marked-p event 'utd)
      (equal (alist-get 'type event) "m.room.encrypted")))

(defun nnmatrix-event-replaces (event)
  "Return the ID of the event that EVENT is an edit of, or nil."
  (let ((content (alist-get 'content event)))
    (and (equal (nnmatrix-get content 'm.relates_to 'rel_type) "m.replace")
         (consp (alist-get 'm.new_content content))
         (nnmatrix-get content 'm.relates_to 'event_id))))

(defun nnmatrix-event-thread (content)
  "Return the ID of the root of the thread CONTENT is in, or nil."
  (and (equal (nnmatrix-get content 'm.relates_to 'rel_type) "m.thread")
       (nnmatrix-get content 'm.relates_to 'event_id)))

(defun nnmatrix-event-parent (content)
  "Return the ID of the event CONTENT is a reply to, or nil.
A thread's message names one for clients without threads, which is
no reply."
  (and (not (eq t (nnmatrix-get content 'm.relates_to 'is_falling_back)))
       (nnmatrix-get content 'm.relates_to 'm.in_reply_to 'event_id)))

(defun nnmatrix-event-redacts (event)
  "Return the ID of the event that EVENT redacts, or nil."
  (and (equal (alist-get 'type event) "m.room.redaction")
       (or (nnmatrix-get event 'redacts)
           ;; Room versions 11 and later.
           (nnmatrix-get event 'content 'redacts))))

(defun nnmatrix-event-message-p (event)
  "Whether EVENT is a message to read, and not an edit, a state event and so on."
  (and (member (alist-get 'type event) nnmatrix-event-message-types)
       (not (assq 'state_key event))
       ;; Redacted before we saw it.
       (alist-get 'content event)
       (not (nnmatrix-event-replaces event))))

(defun nnmatrix-event-mentions-p (content user-id)
  "Whether message CONTENT mentions USER-ID, or the room."
  (if-let* ((mentions (nnmatrix-get content 'm.mentions)))
      (or (eq t (nnmatrix-get mentions 'room))
          (let ((ids (nnmatrix-get mentions 'user_ids)))
            (and (vectorp ids) (seq-contains-p ids user-id) t)))
    (when-let* ((html (nnmatrix-get content 'formatted_body))
                ((stringp html)))
      (or (and (string-search (concat "matrix.to/#/" user-id) html) t)
          (and (string-search (concat "matrix.to/#/" (url-hexify-string user-id)) html) t)))))

;;;; Text

(defun nnmatrix-event-strip-reply-fallback (body html)
  "Return (BODY . HTML) of a reply without the message it replies to.
Older clients repeat that, as \"> \" lines at the beginning of
BODY and in an <mx-reply> element of HTML."
  (let* ((end (and (stringp html) (string-match "</mx-reply>" html) (match-end 0))))
    (cons (if (and (stringp body) (string-prefix-p "> " body)
                   (string-match (rx bos (+ "> " (* nonl) "\n") (* "\n")) body)
                   (< (match-end 0) (length body)))
              (substring body (match-end 0))
            body)
          (if end (substring html end) html))))

(defun nnmatrix-event-file-p (type content)
  "Whether an event of TYPE with CONTENT has a file."
  (and (or (equal type "m.sticker")
           (member (nnmatrix-get content 'msgtype) nnmatrix-event-media-types))
       (stringp (nnmatrix-event-file-url content))))

(defun nnmatrix-event-file-url (content)
  "Return the mxc: URL of the file of message CONTENT, or nil."
  (or (nnmatrix-get content 'url)
      (nnmatrix-get content 'file 'url)))

(defun nnmatrix-event-file-name (content)
  "Return the name of the file of message CONTENT."
  (let ((name (or (nnmatrix-get content 'filename) (nnmatrix-get content 'body))))
    (if (and (stringp name) (not (string-blank-p name)))
        (file-name-nondirectory (nnmatrix-event--one-line name))
      "file")))

(defun nnmatrix-event--poll-text (content)
  "Return the text of the poll that CONTENT starts."
  (cl-labels ((text (object)
                (or (nnmatrix-get object 'org.matrix.msc1767.text)
                    (nnmatrix-get object 'body)
                    (let ((parts (nnmatrix-get object 'm.text)))
                      (and (vectorp parts) (> (length parts) 0)
                           (nnmatrix-get (aref parts 0) 'body)))
                    "?")))
    (let ((poll (or (nnmatrix-get content 'org.matrix.msc3381.poll.start)
                    (nnmatrix-get content 'm.poll))))
      (concat "Poll: " (text (nnmatrix-get poll 'question))
              (mapconcat (lambda (answer) (concat "\n- " (text answer)))
                         (append (nnmatrix-get poll 'answers) nil) "")))))

(defun nnmatrix-event-text (type content &optional name)
  "Return the plain text of an event of TYPE with CONTENT, by someone called NAME.
Of a file without a caption, that is its kind and name."
  (let* ((msgtype (nnmatrix-get content 'msgtype))
         (body (nnmatrix-get content 'body))
         (body (if (stringp body) body "")))
    (cond
     ((member type nnmatrix-event-poll-types) (nnmatrix-event--poll-text content))
     ((equal type "m.room.encrypted") "[not decrypted]")
     ((equal type "m.sticker") (format "[sticker: %s]" body))
     ((member msgtype nnmatrix-event-media-types)
      (let ((filename (nnmatrix-get content 'filename)))
        (if (and (stringp filename) (not (equal filename body)) (not (string-blank-p body)))
            body                        ; A caption (MSC2530).
          (format "[%s: %s]" (string-remove-prefix "m." msgtype)
                  (nnmatrix-event-file-name content)))))
     ((equal msgtype "m.location")
      (concat body (if-let* ((uri (nnmatrix-get content 'geo_uri)))
                       (concat "\n" uri)
                     "")))
     (t
      (let ((body (if (nnmatrix-get content 'm.relates_to 'm.in_reply_to)
                      (car (nnmatrix-event-strip-reply-fallback body nil))
                    body)))
        (if (equal msgtype "m.emote")
            (format "* %s %s" (or name "") body)
          body))))))

(defun nnmatrix-event-html (content)
  "Return the HTML of message CONTENT, or nil if it has only text."
  (when-let* (((equal (nnmatrix-get content 'format) "org.matrix.custom.html"))
              (html (nnmatrix-get content 'formatted_body))
              ((stringp html)))
    (let ((html (cdr (nnmatrix-event-strip-reply-fallback nil html)))
          (case-fold-search t))
      ;; Custom emoji: pictures Gnus cannot fetch, with their name as text.
      (replace-regexp-in-string
       (rx "<img" (+ (not (in ">"))) ">")
       (lambda (tag)
         (save-match-data
           (if (string-match (rx blank (or "alt" "title") "=\"" (group (* (not (in "\"")))) "\"")
                             tag)
               (match-string 1 tag)
             "")))
       html t t))))

(defun nnmatrix-event-first-line (text)
  "Return the first line of TEXT that says something, cut to 120 columns."
  (truncate-string-to-width
   (nnmatrix-event--one-line
    (or (cl-find-if-not #'string-blank-p (split-string text "\n")) ""))
   120 nil nil "…"))

(provide 'nnmatrix-event)

;;; nnmatrix-event.el ends here
