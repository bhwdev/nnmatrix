;;; nnmatrix.el --- Read and write Matrix rooms in Gnus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.

;; Author: Ben H. W. <foss@bhw.name>
;; Maintainer: Ben H. W. <foss@bhw.name>
;; URL: https://github.com/bhwdev/nnmatrix
;; Version: 0.2.1
;; Package-Requires: ((emacs "29.1") (plz "0.9"))
;; Keywords: comm, news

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

;; A Gnus back end for Matrix, with end-to-end encryption.
;;
;;   (add-to-list 'gnus-secondary-select-methods '(nnmatrix "matrix"))
;;
;; and M-x nnmatrix-login, once.  Each network rooms are bridged to is a
;; group, each conversation in a room a thread, and each message an
;; article; `nnmatrix-group-rules' gives rooms groups of their own.
;;
;; Gnus is answered from a local store (see `nnmatrix-store'), which is
;; kept up to date in the background (see `nnmatrix-sync').  So neither
;; scanning for news nor entering a group waits for the network.
;;
;; See the README.

;;; Code:

(require 'cl-lib)
(require 'gnus)
(require 'gnus-group)
(require 'gnus-int)
(require 'gnus-start)
(require 'gnus-sum)
(require 'nnheader)
(require 'nnoo)
(require 'range)

(require 'nnmatrix-api)
(require 'nnmatrix-article)
(require 'nnmatrix-event)
(require 'nnmatrix-post)
(require 'nnmatrix-push)
(require 'nnmatrix-recovery)
(require 'nnmatrix-search)
(require 'nnmatrix-store)
(require 'nnmatrix-sync)
(require 'nnmatrix-verify)

(defcustom nnmatrix-connect-on-open t
  "Whether opening the server, as starting Gnus does, connects to Matrix.
Otherwise \\[nnmatrix-connect] does; until then Gnus shows what is
stored."
  :type 'boolean
  :group 'nnmatrix)

(nnoo-declare nnmatrix)

(defvoo nnmatrix-user-id nil
  "The user ID whose rooms this server has.
Nil for the only one that has logged in.")

(defvoo nnmatrix-status-string "")

(nnoo-define-basics nnmatrix)

;;;; Servers

(defvar nnmatrix--servers nil
  "Alist of the servers opened to their sessions.")

(defvar nnmatrix--server nil
  "The server last used.")

(defun nnmatrix--session (server)
  "Return the session of SERVER (or the one last used), or nil if it is not open."
  (let ((session (alist-get (or server nnmatrix--server) nnmatrix--servers nil nil #'equal)))
    (when (and session (nnmatrix-store-live-p (nnmatrix-session-store session)))
      (when server
        (setq nnmatrix--server server))
      session)))

(defun nnmatrix--store (server)
  "Return the store of SERVER, or nil, having reported that it is not open."
  (if-let* ((session (nnmatrix--session server)))
      (nnmatrix-session-store session)
    (nnheader-report 'nnmatrix "Server %s is not open" (or server nnmatrix--server))))

(defun nnmatrix--user-id (server defs)
  "Return the user ID of SERVER, defined by DEFS, or nil."
  (or (cadr (assq 'nnmatrix-user-id defs))
      (and (string-prefix-p "@" server) server)
      (progn
        (nnmatrix-sync--read-sessions)
        (and nnmatrix-sessions (null (cdr nnmatrix-sessions))
             (caar nnmatrix-sessions)))))

(deffoo nnmatrix-open-server (server &optional defs)
  (or (and (nnmatrix-server-opened server) t)
      (let* ((user-id (nnmatrix--user-id server defs))
             (session (and user-id (nnmatrix-session user-id))))
        (cond
         ((null user-id)
          (nnheader-report 'nnmatrix (if nnmatrix-sessions
                                         "Several accounts: set nnmatrix-user-id in the server's definition"
                                       "Not logged in: M-x nnmatrix-login")))
         ((null session)
          (nnheader-report 'nnmatrix "%s is not logged in: M-x nnmatrix-login" user-id))
         (t
          (condition-case err
              (let ((store (nnmatrix-session-open-store session)))
                (nnmatrix--regroup-if-needed store)
                (setf (alist-get server nnmatrix--servers nil nil #'equal) session)
                (setq nnmatrix--server server)
                (nnoo-change-server 'nnmatrix server defs)
                (when (and nnmatrix-connect-on-open
                           (not (nnmatrix-session-connected-p session)))
                  ;; Not here: starting the proxy takes a moment, and what is
                  ;; stored can be read without it.
                  (nnmatrix--connect-soon session))
                ;; Of what came before, when nobody asked, Gnus knows nothing.
                (when (nnmatrix-store-changed store)
                  (nnmatrix--changed session))
                t)
            (error (nnheader-report 'nnmatrix "%s" (error-message-string err)))))))))

(defun nnmatrix--connect-soon (session)
  "Connect SESSION in a moment, unless it is about to be."
  (unless (nnmatrix-session-connect-timer session)
    (setf (nnmatrix-session-connect-timer session)
          (run-at-time 0 nil #'nnmatrix--connect-if-about-to session))))

(defun nnmatrix--connect-if-about-to (session)
  "Connect SESSION now if `nnmatrix--connect-soon' is about to.
Say if that fails."
  (when-let* ((timer (nnmatrix-session-connect-timer session)))
    (cancel-timer timer)
    (setf (nnmatrix-session-connect-timer session) nil)
    (with-demoted-errors "%S"
      (nnmatrix-connect (nnmatrix-session-user-id session)))))

(defun nnmatrix--regroup-if-needed (store)
  "Move the rooms of STORE if the rules of their groups have changed."
  (let ((rules (secure-hash 'sha256 (prin1-to-string (list nnmatrix-group-rules nnmatrix-networks)))))
    (unless (equal rules (nnmatrix-store-meta store "rules"))
      (nnmatrix-store-regroup store)
      (nnmatrix-store-set-meta store "rules" rules))))

(deffoo nnmatrix-server-opened (&optional server)
  (and (nnmatrix--session server) t))

(deffoo nnmatrix-close-server (&optional server _defs)
  (let ((server (or server nnmatrix--server)))
    (when-let* ((session (alist-get server nnmatrix--servers nil nil #'equal)))
      (setf (alist-get server nnmatrix--servers nil 'remove #'equal) nil)
      ;; Unless another server has it too.
      (unless (rassq session nnmatrix--servers)
        (nnmatrix-disconnect (nnmatrix-session-user-id session))
        (nnmatrix-store-close (nnmatrix-session-store session))))
    (nnoo-close-server 'nnmatrix server)
    t))

(deffoo nnmatrix-request-close ()
  (dolist (server (mapcar #'car nnmatrix--servers))
    (nnmatrix-close-server server))
  t)

(deffoo nnmatrix-status-message (&optional server)
  (let ((session (nnmatrix--session server)))
    (or (and session (nnmatrix-session-error session))
        nnmatrix-status-string)))

;;;; Groups

(defun nnmatrix--insert-active (group)
  "Insert the active line of GROUP, as `nnmatrix-store-groups' gives it."
  (pcase-let ((`(,name ,low ,high . ,_) group))
    (insert (format "%s %d %d y\n" name high low))))

(deffoo nnmatrix-request-list (&optional server)
  (when-let* ((store (nnmatrix--store server)))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (mapc #'nnmatrix--insert-active (nnmatrix-store-groups store)))
    t))

(deffoo nnmatrix-retrieve-groups (_groups &optional server)
  (and (nnmatrix-request-list server) 'active))

(deffoo nnmatrix-request-newgroups (date &optional server)
  (when-let* ((store (nnmatrix--store server)))
    (let ((since (or (ignore-errors (float-time (date-to-time date))) 0)))
      (with-current-buffer nntp-server-buffer
        (erase-buffer)
        (dolist (group (nnmatrix-store-groups store))
          ;; A day's grace: the group may have been made while Gnus was not
          ;; looking.  Gnus leaves out those it knows.
          (when (> (nth 4 group) (- since 86400))
            (nnmatrix--insert-active group)))))
    t))

(deffoo nnmatrix-request-group (group &optional server fast _info)
  (when-let* ((store (nnmatrix--store server)))
    (pcase (nnmatrix-store-group store group)
      (`(,_ ,low ,high . ,_)
       (unless fast
         (with-current-buffer nntp-server-buffer
           (erase-buffer)
           (insert (format "211 %d %d %d %s\n" (max 0 (- high low -1)) low high group))))
       t)
      (_ (nnheader-report 'nnmatrix "No group %s" group)))))

(deffoo nnmatrix-close-group (_group &optional _server)
  t)

(deffoo nnmatrix-request-create-group (group &optional server _args)
  ;; Groups are made by the rules, not by hand.
  (and (nnmatrix-store-group (nnmatrix--store server) group) t))

(deffoo nnmatrix-request-group-description (group &optional server)
  (when-let* ((store (nnmatrix--store server))
              (row (nnmatrix-store-group store group)))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (insert group "\t" (nnmatrix-event--one-line (or (nth 3 row) group)) "\n"))
    t))

(deffoo nnmatrix-request-list-newsgroups (&optional server)
  (when-let* ((store (nnmatrix--store server)))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (pcase-dolist (`(,name ,_ ,_ ,title . ,_) (nnmatrix-store-groups store))
        (insert name "\t" (nnmatrix-event--one-line (or title name)) "\n")))
    t))

(deffoo nnmatrix-request-scan (&optional _group server)
  ;; News come by themselves; but do not wait any longer to try again.
  (when-let* ((session (nnmatrix--session server))
              ((nnmatrix-session-connected-p session)))
    (nnmatrix-sync session))
  t)

(deffoo nnmatrix-request-type (_group &optional _article)
  ;; So that followups are posted, not mailed.
  'news)

;;;; Read state

(defun nnmatrix--read-ranges (unread high)
  "Return the ranges of the articles up to HIGH that are not among UNREAD, sorted."
  (let ((from 1) (ranges nil))
    (dolist (number (append unread (list (1+ high))))
      (when (< from number)
        (push (if (= from (1- number)) from (cons from (1- number))) ranges))
      (setq from (1+ number)))
    (nreverse ranges)))

(defun nnmatrix--summary-open-p (group)
  "Whether the group with the full name GROUP is open in a summary."
  (gnus-buffer-live-p (gnus-summary-buffer-name group)))

(deffoo nnmatrix-request-update-info (group info &optional server)
  (when-let* ((session (nnmatrix--session server))
              (store (nnmatrix-session-store session))
              (row (nnmatrix-store-group store group)))
    (nnmatrix--set-parameters info session)
    ;; While the group is open, its summary decides.  Leaving it, Gnus tells
    ;; what has changed since its info was made: were that changed under it,
    ;; what was read elsewhere meanwhile would become unread again.
    (unless (nnmatrix--summary-open-p (gnus-info-group info))
      (setf (gnus-info-read info)
            (nnmatrix--read-ranges (nnmatrix-store-unread store group) (nth 2 row))))
    t))

(defun nnmatrix--set-parameters (info session)
  "Give INFO, of a group of SESSION, the parameters it lacks.
Those the user has set are left alone."
  (let ((epoch (nnmatrix-store-epoch (nnmatrix-session-store session)))
        (parameters (gnus-info-params info)))
    (cl-flet ((add (name value)
                (unless (assq name parameters)
                  (gnus-group-set-parameter info name value))))
      ;; Gnus evaluates these two: without the quotes they would be errors,
      ;; which it ignores.  Without the first, a conversation whose beginning
      ;; has been read falls apart.  By the second, messages that say the
      ;; same are no thread.
      (add 'gnus-fetch-old-headers '('some))
      (add 'gnus-summary-thread-gathering-function '(#'gnus-gather-threads-by-references))
      (add 'gcc-self 'none)
      (add 'posting-style `((address ,(nnmatrix-event-address (nnmatrix-session-user-id session))))))
    ;; The numbers of a new store mean other messages: what Gnus has ticked
    ;; by number in the old one means nothing.
    (unless (equal epoch (cdr (assq 'nnmatrix-epoch parameters)))
      (when (assq 'nnmatrix-epoch parameters)
        (setf (gnus-info-marks info) nil))
      (gnus-group-set-parameter info 'nnmatrix-epoch epoch))))

(deffoo nnmatrix-request-set-mark (group actions &optional server)
  (when-let* ((session (nnmatrix--session server))
              (store (nnmatrix-session-store session)))
    (nnmatrix-store-transaction store
      (pcase-dolist (`(,range ,action ,marks) actions)
        (when (memq 'read marks)
          (let ((read (memq action '(add set))))
            (dolist (part (if (numberp (cdr-safe range)) (list range) (ensure-list range)))
              (pcase-let ((`(,low . ,high) (if (consp part) part (cons part part))))
                (nnmatrix-store-mark store group low high read)
                (when read
                  (nnmatrix-store-acknowledge store group low high))))))))
    (nnmatrix-send-receipts session)
    nil))

;;;; Articles

(defun nnmatrix--messages (store group articles)
  "Return the messages of GROUP in STORE that ARTICLES, a list, names.
By their numbers, sorted, or by their Message-IDs."
  (if (stringp (car articles))
      (cl-loop for article in articles
               for event-id = (nnmatrix-event-from-message-id article)
               for message = (and event-id (nnmatrix-store-message store event-id))
               when message collect message)
    (when articles
      (let ((messages (nnmatrix-store-messages store group (apply #'min articles)
                                               (apply #'max articles))))
        (if (length= articles (length messages))
            messages
          (let ((wanted (make-hash-table)))
            (dolist (article articles)
              (puthash article t wanted))
            (cl-remove-if-not (lambda (message) (gethash (nnmatrix-message-number message) wanted))
                              messages)))))))

(defun nnmatrix--ancestors (store messages)
  "Return the ancestors of MESSAGES that are not among them, from STORE."
  (let ((seen (make-hash-table :test #'equal)) (ancestors nil))
    (dolist (message messages)
      (puthash (nnmatrix-message-event-id message) t seen))
    (dolist (message messages)
      (dolist (event-id (nnmatrix-article-references message))
        (unless (gethash event-id seen)
          (puthash event-id t seen)
          (when-let* ((ancestor (nnmatrix-store-message store event-id)))
            (push ancestor ancestors)))))
    ancestors))

(deffoo nnmatrix-retrieve-headers (articles &optional group server fetch-old)
  (when-let* ((store (nnmatrix--store server)))
    (let ((messages (nnmatrix--messages store group articles)))
      (when fetch-old
        ;; Gnus wants what connects the threads it shows: that and no more.
        (setq messages (sort (append messages (nnmatrix--ancestors store messages))
                             (lambda (a b)
                               (< (nnmatrix-message-number a) (nnmatrix-message-number b))))))
      (with-current-buffer nntp-server-buffer
        (erase-buffer)
        (dolist (message messages)
          ;; One that cannot be shown should not hide the others.
          (let ((start (point)))
            (condition-case err
                (nnmatrix-article-insert-nov message)
              (error
               (delete-region start (point))
               (message "Nnmatrix: Message %s left out: %s" (nnmatrix-message-event-id message)
                        (error-message-string err))))))))
    'nov))

(defun nnmatrix--event-id (store article group)
  "Return the event ID of ARTICLE, a number in GROUP of STORE or a Message-ID."
  (if (numberp article)
      (nnmatrix-store-event-id store group article)
    (nnmatrix-event-from-message-id article)))

(defun nnmatrix--insert-article (article group server buffer head-only)
  "Insert ARTICLE of GROUP on SERVER into BUFFER; return (GROUP . NUMBER).
If HEAD-ONLY, its headers alone."
  (when-let* ((session (nnmatrix--session server))
              (store (nnmatrix-session-store session)))
    (if-let* ((event-id (nnmatrix--event-id store article group))
              (message (nnmatrix-store-message store event-id))
              (place (nnmatrix-store-number store event-id)))
        (progn
          ;; Made elsewhere: fetching an image, other requests are answered.
          (let ((text (with-temp-buffer
                        (nnmatrix-article-insert session message (car place) head-only)
                        (buffer-string))))
            (with-current-buffer (or buffer nntp-server-buffer)
              (erase-buffer)
              (insert text)))
          place)
      (nnheader-report 'nnmatrix "No such message: %s" article))))

(deffoo nnmatrix-request-article (article &optional group server to-buffer)
  (nnmatrix--insert-article article group server to-buffer nil))

(deffoo nnmatrix-request-head (article &optional group server)
  ;; Without this, Gnus asks for the article, and its images.
  (nnmatrix--insert-article article group server nil t))

(deffoo nnmatrix-request-thread (header &optional group server)
  (when-let* ((store (nnmatrix--store server))
              (event-id (nnmatrix-event-from-message-id (mail-header-id header))))
    (when-let* ((numbers (sort (mapcar #'nnmatrix-message-number
                                       (nnmatrix-store-conversation-messages store event-id))
                               #'<)))
      (let ((gnus-newsgroup-name (or gnus-newsgroup-name group)))
        (gnus-fetch-headers numbers nil t)))))

(deffoo nnmatrix-request-expire-articles (articles &optional _group _server _force)
  ;; Nothing expires.
  articles)

(deffoo nnmatrix-request-post (&optional server)
  (if-let* ((session (nnmatrix--session server)))
      (condition-case err
          (nnmatrix-post session)
        (nnmatrix-error (nnheader-report 'nnmatrix "%s" (cadr err)))
        (user-error (nnheader-report 'nnmatrix "%s" (error-message-string err))))
    (nnmatrix--store server)))

;; There is no `nnmatrix-request-accept-article', on purpose: neither a Gcc
;; nor copying an article to a group should say something in a room.

;;;; Telling Gnus

(defvar nnmatrix-refresh-hook nil
  "Hook run when Gnus has been told of changes: new messages, or read elsewhere.")

(defvar nnmatrix--refresh-timer nil
  "Timer that tells Gnus what has changed.")

(defun nnmatrix--changed (_session)
  "Tell Gnus soon what has changed.  For `nnmatrix-sync-functions'."
  ;; When Emacs is idle, and so not in the middle of a command of Gnus's
  ;; that waits for another server: this changes what that works on.
  (unless (memq nnmatrix--refresh-timer timer-idle-list)
    (setq nnmatrix--refresh-timer
          (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.5) nil #'nnmatrix--refresh))))

(add-hook 'nnmatrix-sync-functions #'nnmatrix--changed)

(defun nnmatrix--refresh ()
  "Tell Gnus what has changed in the stores, if it is running."
  (setq nnmatrix--refresh-timer nil)
  (when (and (gnus-alive-p) gnus-newsrc-hashtb)
    (let ((changed (cl-loop for session in (delete-dups (mapcar #'cdr nnmatrix--servers))
                            for store = (nnmatrix-session-store session)
                            when (nnmatrix-store-live-p store)
                            collect (cons session (nnmatrix-store-take-changed store)))))
      (pcase-dolist (`(,server . ,session) nnmatrix--servers)
        (dolist (group (alist-get session changed))
          (with-demoted-errors "Nnmatrix: %S"
            (nnmatrix--refresh-group server session group))))
      (when (cl-some #'cdr changed)
        (run-hooks 'nnmatrix-refresh-hook)))))

(defun nnmatrix--exit-group ()
  "Have Gnus told the read state of the group being left, once it is.
While its summary was open, Gnus was told nothing of it: of messages
read elsewhere, or written by the user, meanwhile.  For
`gnus-exit-group-hook'."
  (when-let* ((method (gnus-find-method-for-group gnus-newsgroup-name))
              ((eq (car method) 'nnmatrix))
              (session (nnmatrix--session (cadr method)))
              (store (nnmatrix-session-store session)))
    (nnmatrix-store--changed store (gnus-group-real-name gnus-newsgroup-name))
    (nnmatrix--changed session)))

(add-hook 'gnus-exit-group-hook #'nnmatrix--exit-group)

(defun nnmatrix--refresh-group (server session group)
  "Tell Gnus what has changed in GROUP of SERVER, which has SESSION."
  (let* ((method (gnus-server-to-method (concat "nnmatrix:" server)))
         (full-name (gnus-group-full-name group method))
         (info (gnus-get-info full-name)))
    (pcase-let ((`(,_ ,low ,high . ,_) (nnmatrix-store-group (nnmatrix-session-store session) group)))
      (gnus-set-active full-name (cons low high))
      (if (not info)
          (nnmatrix--subscribe full-name)
        (nnmatrix-request-update-info group info server)
        (gnus-get-unread-articles-in-group info (gnus-active full-name))
        (with-current-buffer gnus-group-buffer
          (gnus-group-update-group full-name t))
        (gnus-dribble-touch)))))

(defun nnmatrix--subscribe (group)
  "Subscribe to the new GROUP, as Gnus would if it found it by itself."
  (unless (or (member group gnus-killed-list) (member group gnus-zombie-list)
              (and gnus-killed-hashtb (gethash group gnus-killed-hashtb)))
    (pcase (gnus-matches-options-n group)
      ('ignore nil)
      ('subscribe
       (gnus-call-subscribe-functions gnus-subscribe-options-newsgroup-method group))
      (_ (gnus-call-subscribe-functions gnus-subscribe-newsgroup-method group)))
    (with-current-buffer gnus-group-buffer
      (when-let* ((info (gnus-get-info group)))
        (gnus-request-update-info info (gnus-find-method-for-group group))
        (gnus-get-unread-articles-in-group info (gnus-active group)))
      (gnus-group-update-group group))))

(defun nnmatrix--after-login (_session)
  "Let Gnus open the servers it could not before a login."
  (when (gnus-alive-p)
    (pcase-dolist (`(,method ,status) (copy-sequence gnus-opened-servers))
      (when (and (eq (car-safe method) 'nnmatrix) (not (eq status 'ok)))
        (gnus-remove-denial method)
        (gnus-open-server method)))))

(add-hook 'nnmatrix-login-functions #'nnmatrix--after-login)

;;;; For other programs

(defun nnmatrix-article-message (group number)
  "Return (SESSION . MESSAGE) of the article NUMBER of GROUP, a full name, or nil."
  (when-let* ((session (nnmatrix--session (cadr (gnus-find-method-for-group group))))
              (store (nnmatrix-session-store session))
              (event-id (nnmatrix-store-event-id store (gnus-group-real-name group) number)))
    (cons session (nnmatrix-store-message store event-id))))

(defun nnmatrix-room-articles (session room-id count)
  "Return the last COUNT messages of ROOM-ID on SESSION as (GROUP . NUMBERS).
GROUP is a full name; the last message is the last of NUMBERS."
  (let ((store (nnmatrix-session-store session)))
    (cons (gnus-group-full-name (plist-get (nnmatrix-store-room store room-id) :group)
                                (gnus-server-to-method
                                 (concat "nnmatrix:" (car (rassq session nnmatrix--servers)))))
          (mapcar #'nnmatrix-message-number
                  (nnmatrix-store-latest-messages store room-id count)))))

;;;; In the summary

(defun nnmatrix--summary-message ()
  "Return (SESSION . MESSAGE) of the article at point in the summary."
  (unless (derived-mode-p 'gnus-summary-mode)
    (unless (gnus-buffer-live-p gnus-summary-buffer)
      (user-error "Nnmatrix: No summary"))
    (set-buffer gnus-summary-buffer))
  (let* ((header (or (gnus-summary-article-header)
                     (user-error "Nnmatrix: No article here")))
         (event-id (or (nnmatrix-event-from-message-id (mail-header-id header))
                       (user-error "Nnmatrix: Not a Matrix message")))
         (session (or (cl-loop for (_ . session) in nnmatrix--servers
                               when (and (nnmatrix-store-live-p (nnmatrix-session-store session))
                                         (nnmatrix-store-room-of (nnmatrix-session-store session)
                                                                 event-id))
                               return session)
                      (user-error "Nnmatrix: Not in an open server"))))
    (cons session (nnmatrix-store-message (nnmatrix-session-store session) event-id))))

(defun nnmatrix-summary-older (&optional pages)
  "Fetch older messages of the room of the message at point, and show them.
Those missing before it, or before the oldest one there is of the
room; a page of them, or as many PAGES as the prefix argument says."
  (interactive "p")
  (save-current-buffer
    (pcase-let* ((`(,session . ,message) (nnmatrix--summary-message))
                 (store (nnmatrix-session-store session))
                 (room (nnmatrix-message-room-id message))
                 (group (gnus-group-real-name gnus-newsgroup-name))
                 (before (nth 1 (nnmatrix-store-group store group)))
                 (count 0) (more t))
      (unless (nnmatrix-session-connected-p session)
        (user-error "Nnmatrix: Not connected"))
      (message "Nnmatrix: Fetching older messages...")
      ;; A page may have no messages: events of other kinds do not count.
      (cl-loop with left = (or pages 1) with empty = 0
               while (and more (> left 0) (< empty 10))
               do (let ((fetched (nnmatrix-fetch-older session room (nnmatrix-message-event-id message))))
                    (cond ((null fetched) (setq more nil))
                          ((zerop fetched) (cl-incf empty))
                          (t (cl-incf count fetched) (cl-decf left) (setq empty 0)))))
      (let ((numbers (and (> count 0)
                          (cl-loop for message in (nnmatrix-store-messages
                                                   store group
                                                   (nth 1 (nnmatrix-store-group store group)) (1- before))
                                   collect (nnmatrix-message-number message)))))
        (when numbers
          (nnmatrix--summary-insert numbers)))
      (message "Nnmatrix: %s" (cond ((> count 0) (format "%d older messages" count))
                                    (more "No older messages there; try again for those before")
                                    (t "This is where the room begins"))))))

(defun nnmatrix--summary-insert (numbers)
  "Show the articles NUMBERS, older than the group's first so far, in the summary."
  (let* ((shown (sort (mapcar #'gnus-data-number gnus-newsgroup-data) #'<))
         (all (gnus-sorted-nunion shown numbers))
         (point (gnus-summary-article-number)))
    (setq gnus-newsgroup-active (cons (min (car numbers) (car gnus-newsgroup-active))
                                      (cdr gnus-newsgroup-active))
          ;; All are read anew: a conversation may turn out to have begun
          ;; before, and then those shown hang from another message.
          gnus-newsgroup-headers nil
          gnus-newsgroup-dependencies (gnus-make-hashtable (length all)))
    (gnus-summary-insert-articles all)
    (gnus-summary-limit all)
    (gnus-summary-goto-subject point)
    (gnus-summary-position-point)))

(defun nnmatrix-summary-copy-link ()
  "Copy a link to the message at point, which any Matrix client opens."
  (interactive)
  (save-current-buffer
    (pcase-let ((`(,_ . ,message) (nnmatrix--summary-message)))
      (let ((link (format "https://matrix.to/#/%s/%s"
                          (url-hexify-string (nnmatrix-message-room-id message))
                          (url-hexify-string (nnmatrix-message-event-id message)))))
        (kill-new link)
        (message "%s" link)))))

(defun nnmatrix-status ()
  "Say how each account is connected."
  (interactive)
  (nnmatrix-sync--read-sessions)
  (if (null nnmatrix-sessions)
      (message "Nnmatrix: Not logged in; M-x nnmatrix-login does that")
    (message "%s"
             (mapconcat
              (pcase-lambda (`(,user-id . ,session))
                (format "%s: %s" user-id
                        (cond ((not (nnmatrix-session-connected-p session))
                               (concat "not connected"
                                       (and (nnmatrix-session-error session)
                                            (format " (%s)" (nnmatrix-session-error session)))))
                              ((nnmatrix-session-error session)
                               (format "trying again (%s)" (nnmatrix-session-error session)))
                              ((nnmatrix-session-has-synced-p session)
                               (format "connected, by %s"
                                       (if (eq (nnmatrix-session-protocol session) 'sss)
                                           "sliding sync" "/v3/sync")))
                              (t "connecting"))))
              nnmatrix-sessions "\n"))))

(gnus-declare-backend "nnmatrix" 'post-mail 'address 'server-marks)

(provide 'nnmatrix)

;;; nnmatrix.el ends here
