;;; nnmatrix-article.el --- Matrix messages as articles  -*- lexical-binding: t; -*-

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

;; A message of the store as Gnus reads it: a line of an overview, or an
;; article.  Only its files come from the network, and only images that
;; are not too large by themselves; the rest are buttons.

;;; Code:

(require 'cl-lib)
(require 'mail-parse)
(require 'mailcap)
(require 'seq)
(require 'xml)

(require 'nnmatrix-api)
(require 'nnmatrix-event)
(require 'nnmatrix-store)

(eval-when-compile
  (require 'mm-decode))                 ; `mm-handle-type' is a macro.

(defvar mm-extern-function-alist)
(declare-function mm-disable-multibyte "mm-util")
(declare-function nnmatrix--connect-if-about-to "nnmatrix")

(defcustom nnmatrix-image-max-size (* 5 1024 1024)
  "Size in bytes up to which an image is fetched when its message is shown.
Emacs waits for it meanwhile, or until \\[keyboard-quit].  Larger
ones, and other files, are fetched when asked for."
  :type 'natnum
  :group 'nnmatrix)

(defcustom nnmatrix-media-directory (locate-user-emacs-file "nnmatrix-media/")
  "Where fetched files are kept, or nil not to keep them."
  :type '(choice directory (const :tag "Not kept" nil))
  :group 'nnmatrix)

(defcustom nnmatrix-media-max-size (* 500 1024 1024)
  "How many bytes of files to keep, about.
The least recently used ones are deleted first."
  :type 'natnum
  :group 'nnmatrix)

;;;; Files

(defvar nnmatrix-article--media-pruned nil
  "When the kept files were last looked over.")

(defun nnmatrix-article--media-file (mxc)
  "Return the file that MXC, an mxc: URL, is kept in, or nil."
  (and nnmatrix-media-directory
       (expand-file-name (secure-hash 'sha256 mxc) nnmatrix-media-directory)))

(defun nnmatrix-article--kept-media (mxc)
  "Return the data of MXC, a unibyte string, if it is kept."
  (when-let* ((file (nnmatrix-article--media-file mxc))
              ((file-readable-p file)))
    (ignore-errors (set-file-times file)) ; Used just now.
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun nnmatrix-article--keep-media (mxc data)
  "Keep DATA, that of MXC."
  (when-let* ((file (nnmatrix-article--media-file mxc)))
    (with-demoted-errors "Nnmatrix: Could not keep a file: %S"
      (with-file-modes #o700
        (make-directory nnmatrix-media-directory t))
      (with-file-modes #o600
        (let ((coding-system-for-write 'no-conversion))
          (write-region data nil file nil 'silent)))
      (unless (and nnmatrix-article--media-pruned
                   (< (float-time (time-since nnmatrix-article--media-pruned)) 60))
        (setq nnmatrix-article--media-pruned (current-time))
        (nnmatrix-article--prune-media)))))

(defun nnmatrix-article--prune-media ()
  "Delete the least recently used files above `nnmatrix-media-max-size'."
  (let* ((files (sort (directory-files-and-attributes nnmatrix-media-directory t
                                                      (rx bos (= 64 hex) eos))
                      (lambda (a b)
                        (time-less-p (file-attribute-modification-time (cdr a))
                                     (file-attribute-modification-time (cdr b))))))
         (total (cl-loop for (_ . attributes) in files sum (file-attribute-size attributes))))
    (while (and files (> total nnmatrix-media-max-size))
      (pcase-let ((`(,file . ,attributes) (pop files)))
        (ignore-errors (delete-file file))
        (cl-decf total (file-attribute-size attributes))))))

(defun nnmatrix-article--media-path (mxc)
  "Return the end of the endpoints that MXC, an mxc: URL, is fetched from."
  (unless (string-match (rx bos "mxc://" (group (+ (not (in "/?#")))) "/"
                            (group (+ (not (in "/?#")))) eos)
                        mxc)
    (signal 'nnmatrix-error (list (format "not the address of a file: %s" mxc) nil)))
  (format "%s/%s" (url-hexify-string (match-string 1 mxc))
          (url-hexify-string (match-string 2 mxc))))

(defun nnmatrix-article--old-server-p (plz-error)
  "Whether PLZ-ERROR is that of a homeserver from before Matrix 1.11."
  (and (eql 404 (nnmatrix-error-status plz-error))
       (equal "M_UNRECOGNIZED" (nnmatrix-get (nnmatrix-error-body plz-error) 'errcode))))

(defun nnmatrix-fetch-media (session mxc)
  "Return the data of MXC, an mxc: URL, fetching it on SESSION unless it is kept.
Signal an `nnmatrix-error' if that fails."
  (or (nnmatrix-article--kept-media mxc)
      (let* ((path (nnmatrix-article--media-path mxc))
             (data (condition-case err
                       (nnmatrix-api-wait session (concat "media/download/" path)
                         :version "v1" :as 'binary :timeout 120)
                     (nnmatrix-error
                      (if (nnmatrix-article--old-server-p (nth 2 err))
                          (nnmatrix-api-wait session (concat "download/" path)
                            :category "media" :as 'binary :timeout 120)
                        (signal (car err) (cdr err)))))))
        (nnmatrix-article--keep-media mxc data)
        data)))

(defun nnmatrix-fetch-media-later (session mxc then)
  "Fetch MXC, an mxc: URL, on SESSION in the background, and keep it.
THEN is called, without arguments, once it is kept; not if the
homeserver refuses it.  While SESSION is not connected, or the
homeserver out of reach, the file is awaited: it is fetched when
SESSION syncs (again)."
  (let* ((path (nnmatrix-article--media-path mxc))
         (await (lambda () (push (cons mxc then) (nnmatrix-session-awaited session))))
         (done (lambda (data)
                 (nnmatrix-article--keep-media mxc data)
                 (funcall then)))
         (failed (lambda (err)
                   ;; No answer at all: not the file's fault.
                   (unless (nnmatrix-error-status err)
                     (funcall await)))))
    (if (not (nnmatrix-session-connected-p session))
        (funcall await)
      (condition-case nil
          (nnmatrix-api session (concat "media/download/" path)
            :version "v1" :as 'binary :timeout 120 :queue (nnmatrix-session-queue session)
            :then done
            :else (lambda (err)
                    (if (nnmatrix-article--old-server-p err)
                        (nnmatrix-api session (concat "download/" path)
                          :category "media" :as 'binary :timeout 120 :queue (nnmatrix-session-queue session)
                          :then done :else failed)
                      (funcall failed err))))
        (nnmatrix-proxy-not-running (funcall await))))))

(defun nnmatrix-fetch-awaited-media (session)
  "Fetch the files that SESSION could not be asked for before."
  (let ((awaited (nreverse (nnmatrix-session-awaited session))))
    (setf (nnmatrix-session-awaited session) nil)
    (pcase-dolist (`(,mxc . ,then) awaited)
      (with-demoted-errors "Nnmatrix: %S"
        (if (nnmatrix-article--kept-media mxc)
            (funcall then)
          (nnmatrix-fetch-media-later session mxc then))))))

(defun nnmatrix-article--media-type (content event-type)
  "Return the MIME type of the file of CONTENT, of an event of EVENT-TYPE."
  (let ((type (nnmatrix-get content 'info 'mimetype)))
    (cond ((and (stringp type)
                (string-match-p (rx bos (+ (in "a-zA-Z0-9.+-")) "/" (+ (in "a-zA-Z0-9.+-")) eos) type))
           (downcase type))
          ((mailcap-file-name-to-mime-type (nnmatrix-event-file-name content)))
          ((or (equal event-type "m.sticker")
               (equal (nnmatrix-get content 'msgtype) "m.image"))
           "image/png")
          (t "application/octet-stream"))))

(defun nnmatrix-article--extern (handle)
  "Fetch the file HANDLE, a message/external-body part, stands for.
For `mm-extern-function-alist'."
  (let* ((parameters (cdr (mm-handle-type handle)))
         (mxc (cdr (assq 'url parameters)))
         (session (or (alist-get (cdr (assq 'account parameters)) nnmatrix-sessions nil nil #'equal)
                      (error "Nnmatrix: Not logged in"))))
    (erase-buffer)
    (mm-disable-multibyte)
    (message "Nnmatrix: Fetching %s..." (cdr (assq 'name parameters)))
    (insert (nnmatrix-fetch-media session mxc))
    (message "Nnmatrix: Fetching %s...done" (cdr (assq 'name parameters)))))

(with-eval-after-load 'mm-extern
  (setf (alist-get 'x-nnmatrix mm-extern-function-alist) #'nnmatrix-article--extern))

;;;; Headers

(defun nnmatrix-article-references (message)
  "Return the event IDs of the ancestors of MESSAGE, the first one first."
  ;; The conversation of a thread's message is the thread.
  (pcase-let (((cl-struct nnmatrix-message event-id parent conversation thread-conversation) message))
    (remove event-id (delete-dups (delq nil (list thread-conversation conversation parent))))))

(defun nnmatrix-article--subject (message)
  "Return the subject of MESSAGE."
  (pcase-let* (((cl-struct nnmatrix-message text room alone) message)
               (line (nnmatrix-event-first-line (or text ""))))
    (nnmatrix-event-encode-header
     (if (eql alone 1) line (format "[%s] %s" room line)))))

(defun nnmatrix-article--date (ts)
  "Return the time TS, in milliseconds, for a Date header."
  (let ((system-time-locale "C"))
    (format-time-string "%a, %d %b %Y %H:%M:%S %z" (/ ts 1000))))

(defun nnmatrix-article--type (message)
  "Return the kind of MESSAGE: its msgtype, or else its event type."
  (or (let ((type (nnmatrix-get (nnmatrix-json-parse (nnmatrix-message-content message)) 'msgtype)))
        (and (stringp type) (string-match-p (rx bos (+ (in "a-zA-Z0-9._-")) eos) type) type))
      (nnmatrix-message-type message)))

(defun nnmatrix-article-insert-nov (message)
  "Insert the overview line of MESSAGE."
  (pcase-let (((cl-struct nnmatrix-message number event-id ts sender name room mention size) message))
    (insert (string-join
             (list (number-to-string number)
                   (nnmatrix-article--subject message)
                   (nnmatrix-event-from sender name)
                   (nnmatrix-article--date ts)
                   (nnmatrix-event-message-id event-id)
                   (mapconcat #'nnmatrix-event-message-id (nnmatrix-article-references message) " ")
                   (number-to-string (or size 0))
                   (number-to-string (1+ (cl-count ?\n (or (nnmatrix-message-text message) ""))))
                   ;; No Xref.
                   ""
                   (concat "X-Matrix-Room: " (nnmatrix-event-encode-header room))
                   (concat "X-Matrix-Type: " (nnmatrix-article--type message)))
             "\t")
            (if (eql mention 1) "\tX-Matrix-Mention: yes" "")
            "\n")))

(defun nnmatrix-article--insert-headers (message group edited)
  "Insert the headers of MESSAGE in GROUP, last edited at EDITED (or nil)."
  (pcase-let (((cl-struct nnmatrix-message event-id ts sender name mention room room-id redacted) message)
              (references (nnmatrix-article-references message)))
    (cl-flet ((header (name value) (insert name ": " value "\n")))
      (header "From" (nnmatrix-event-from sender name))
      (header "Newsgroups" group)
      (header "Subject" (nnmatrix-article--subject message))
      (header "Date" (nnmatrix-article--date ts))
      (header "Message-ID" (nnmatrix-event-message-id event-id))
      (when references
        (header "References" (mapconcat #'nnmatrix-event-message-id references " ")))
      (header "X-Matrix-Room" (concat (nnmatrix-event-encode-header room) " (" room-id ")"))
      (header "X-Matrix-Type" (nnmatrix-article--type message))
      (when (eql mention 1) (header "X-Matrix-Mention" "yes"))
      (when edited (header "X-Matrix-Edited" (nnmatrix-article--date edited)))
      (when redacted (header "X-Matrix-Redacted" (nnmatrix-article--date redacted)))
      (header "MIME-Version" "1.0"))))

;;;; Bodies

(defun nnmatrix-article--encoded (text)
  "Return TEXT as the encoded body of a part, and its transfer encoding.
As (BODY . ENCODING)."
  (if (string-match-p (rx bos (* (in "\n\t -~")) eos) text)
      (cons text "7bit")
    (cons (base64-encode-string (encode-coding-string text 'utf-8)) "base64")))

(defun nnmatrix-article--insert-text (type text)
  "Insert TEXT as a part of TYPE, with its headers."
  (pcase-let ((`(,body . ,encoding) (nnmatrix-article--encoded text)))
    (insert (format "Content-Type: text/%s; charset=utf-8\nContent-Transfer-Encoding: %s\n\n%s\n"
                    type encoding body))))

(defun nnmatrix-article--notes (store message)
  "Return (BEFORE . AFTER), lines of text to put around MESSAGE's of STORE."
  (pcase-let* (((cl-struct nnmatrix-message event-id redacted) message)
               (reactions (nnmatrix-store-reactions store event-id)))
    (cons
     (delq nil
           (list
            (and (nnmatrix-store-gap-before-p store event-id)
                 "[Messages are missing before this one: M-x nnmatrix-summary-older fetches them]")
            (and redacted
                 (pcase-let ((`(,name ,ts ,reason) (nnmatrix-store-redaction store event-id)))
                   (format "[Redacted by %s, %s%s]" name
                           (format-time-string "%F %H:%M" (/ ts 1000))
                           (if reason (concat ": " (nnmatrix-event--one-line reason)) ""))))))
     (and reactions
          (list (mapconcat (pcase-lambda (`(,key . ,names))
                             (format "%s %s" (nnmatrix-event--one-line key) (string-join names ", ")))
                           reactions "   "))))))

(defun nnmatrix-article--parameter (name value)
  "Return the MIME parameter NAME with VALUE, for the end of a header."
  (concat "; " (string-trim (mail-header-encode-parameter
                             name (replace-regexp-in-string (rx (in "\"\\")) "_" value)))))

(defvar nnmatrix-missing-image-function nil
  "Function called with images to be fetched, in place of fetching them, or nil.
Bound around a request for an article by what cannot wait.  It is
called with the session and the image's mxc: URL, and the article
then has a button for the image; `nnmatrix-fetch-media-later' gets
it for the next time.")

(defun nnmatrix-article--image (session mxc type size)
  "Return the data of MXC if it is an image to show at once, fetched on SESSION.
TYPE is its MIME type and SIZE what its sender said, or nil.
See `nnmatrix-missing-image-function'."
  (when (and (string-prefix-p "image/" type)
             (<= (or size 0) nnmatrix-image-max-size))
    (or (nnmatrix-article--kept-media mxc)
        (if nnmatrix-missing-image-function
            ;; Connected or not: it can be fetched later.
            (progn (funcall nnmatrix-missing-image-function session mxc)
                   nil)
          (condition-case err
              (progn
                ;; Gnus shows the message once: a button would stay one.
                (nnmatrix--connect-if-about-to session)
                (when (nnmatrix-session-connected-p session)
                  (let ((data (nnmatrix-fetch-media session mxc)))
                    (and (<= (length data) nnmatrix-image-max-size) data))))
            (nnmatrix-error
             (message "Nnmatrix: No image: %s" (cadr err))
             nil)
            ;; Shown without it, then.
            (quit nil))))))

(defun nnmatrix-article--insert-file (session content event-type)
  "Insert the file of CONTENT, of an event of EVENT-TYPE, as a part.
An image is fetched on SESSION, if it may be."
  (let* ((mxc (nnmatrix-event-file-url content))
         (type (nnmatrix-article--media-type content event-type))
         (size (nnmatrix-get content 'info 'size))
         (name (nnmatrix-event-file-name content))
         (data (nnmatrix-article--image session mxc type (and (integerp size) size))))
    (if data
        (insert "Content-Type: " type (nnmatrix-article--parameter "name" name)
                "\nContent-Disposition: inline" (nnmatrix-article--parameter "filename" name)
                "\nContent-Transfer-Encoding: base64\n\n" (base64-encode-string data) "\n")
      (insert "Content-Type: message/external-body; access-type=x-nnmatrix"
              (nnmatrix-article--parameter "url" mxc)
              (nnmatrix-article--parameter "account" (nnmatrix-session-user-id session))
              (nnmatrix-article--parameter "name" name)
              "\nContent-Disposition: attachment" (nnmatrix-article--parameter "filename" name)
              "\nContent-Description: "
              (nnmatrix-event-encode-header
               (concat type (if (integerp size) (concat ", " (file-size-human-readable size 'iec " ")) "")))
              "\n\nContent-Type: " type (nnmatrix-article--parameter "name" name)
              "\nContent-Disposition: attachment" (nnmatrix-article--parameter "filename" name)
              "\nContent-Transfer-Encoding: binary\n\n"))))

(defun nnmatrix-article-insert (session message group &optional head-only)
  "Insert MESSAGE of SESSION's store, in GROUP, as an article.
If HEAD-ONLY, insert its headers alone."
  (pcase-let* ((store (nnmatrix-session-store session))
               ((cl-struct nnmatrix-message event-id type name) message)
               (`(,content . ,edited) (nnmatrix-store-edited store message)))
    (nnmatrix-article--insert-headers message group edited)
    (unless head-only
      (pcase-let* ((`(,before . ,after) (nnmatrix-article--notes store message))
                   (text (nnmatrix-event-text type content name))
                   (html (nnmatrix-event-html content))
                   (file-p (nnmatrix-event-file-p type content))
                   (boundary (secure-hash 'sha1 event-id))
                   (mixed (concat "=-m" boundary)) (alternative (concat "=-a" boundary)))
        (cl-flet ((insert-message ()
                    (let ((text (string-join (append before (and before '(""))
                                                     (list text) (and after '("")) after)
                                             "\n")))
                      (if (not html)
                          (nnmatrix-article--insert-text "plain" text)
                        (cl-flet ((lines (lines)
                                    (mapconcat (lambda (line) (concat "<p>" (xml-escape-string line) "</p>"))
                                               lines "")))
                          (insert "Content-Type: multipart/alternative; boundary=\"" alternative "\"\n\n--"
                                  alternative "\n")
                          (nnmatrix-article--insert-text "plain" text)
                          (insert "--" alternative "\n")
                          (nnmatrix-article--insert-text
                           "html" (concat "<html><body>" (lines before) html (lines after) "</body></html>"))
                          (insert "--" alternative "--\n"))))))
          (if (not file-p)
              (insert-message)
            (insert "Content-Type: multipart/mixed; boundary=\"" mixed "\"\n\n--" mixed "\n")
            (insert-message)
            (insert "--" mixed "\n")
            (nnmatrix-article--insert-file session content type)
            (insert "--" mixed "--\n")))))))

(provide 'nnmatrix-article)

;;; nnmatrix-article.el ends here
