;;; nnmatrix-search.el --- Searching Matrix messages in Gnus  -*- lexical-binding: t; -*-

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

;; An engine for `gnus-search' over the store's index: what is stored, in
;; encrypted rooms too, without the network.  G G in the group buffer and
;; the like use it.  It takes Gnus's query language, as in
;;
;;   from:alice dinner or lunch not "next week"
;;
;; `nnmatrix-search' searches all rooms with it, from anywhere, and shows
;; what it finds as `nnmatrix-search-display-function' has it: by default
;; in a summary.  For another display there are `nnmatrix-search-articles'
;; and, to highlight what was searched for, `nnmatrix-search-regexp'.

;;; Code:

(require 'char-fold)
(require 'cl-lib)
(require 'eieio)
(require 'gnus)
(require 'gnus-search)

(require 'nnmatrix-event)
(require 'nnmatrix-store)

(defvar nnmatrix--servers)
(declare-function gnus-group-read-ephemeral-search-group "gnus-group")
(declare-function nnmatrix--store "nnmatrix")
(declare-function nnmatrix-article-message "nnmatrix")

(defcustom nnmatrix-search-display-function #'nnmatrix-search-display-summary
  "Function that shows what `nnmatrix-search' finds.
Called with the query, which finds something.  It should set
`nnmatrix-search-query' in the buffer it shows."
  :type 'function
  :group 'nnmatrix)

;;;; The engine

(defclass nnmatrix-search-engine (gnus-search-engine)
  ()
  "The engine that searches nnmatrix's stores.")

(defun nnmatrix-search--phrase (string &optional column)
  "Return STRING as a phrase of FTS5's language, in COLUMN only if non-nil.
Nil if there is no word in it.  A * at its end stands for any
continuation."
  (let* ((prefix-p (string-suffix-p "*" string))
         (text (string-trim (nnmatrix-store--fts-text (string-trim string "[\"*]+" "[\"*]+")))))
    (when (string-match-p "[[:alnum:]]" text)
      (format "%s\"%s\"%s" (if column (concat column " : ") "")
              (string-replace "\"" "\"\"" text) (if prefix-p " *" "")))))

(defun nnmatrix-search--expression (expression)
  "Return EXPRESSION of a parsed query as (FTS5 . NEGATED).
Or nil, if it says nothing."
  (pcase expression
    ((pred stringp) (nnmatrix-search--positive (nnmatrix-search--phrase expression)))
    (`(or ,left ,right)
     (let ((left (nnmatrix-search--expression left)) (right (nnmatrix-search--expression right)))
       (if (and left right)
           (if (or (cdr left) (cdr right))
               (user-error "Nnmatrix: Cannot search for \"or not\"")
             (cons (format "(%s OR %s)" (car left) (car right)) nil))
         (or left right))))
    (`(not ,negated)
     (when-let* ((negated (nnmatrix-search--expression negated)))
       (cons (car negated) (not (cdr negated)))))
    (`(,(or 'from 'sender 'address) . ,who)
     (nnmatrix-search--positive (nnmatrix-search--phrase who "who")))
    (`(,(or 'room 'to 'recipient 'list-id) . ,room)
     (nnmatrix-search--positive (nnmatrix-search--phrase room "room")))
    (`(,(or 'subject 'body 'text) . ,text)
     (nnmatrix-search--positive (nnmatrix-search--phrase text "text")))
    (`(,_ . ,(and (pred stringp) value))
     (nnmatrix-search--positive (nnmatrix-search--phrase value)))))

(defun nnmatrix-search--positive (fts)
  "Return FTS, unless nil, as an expression that is not negated."
  (and fts (cons fts nil)))

(defun nnmatrix-search--query (parsed)
  "Return the query PARSED, of `gnus-search-parse-query', in FTS5's language."
  (let* ((expressions (delq nil (mapcar #'nnmatrix-search--expression parsed)))
         (wanted (mapcar #'car (cl-remove-if #'cdr expressions)))
         (unwanted (mapcar #'car (cl-remove-if-not #'cdr expressions))))
    (unless wanted
      (user-error "Nnmatrix: Say what to search for, not only what not"))
    (concat (string-join wanted " AND ")
            (mapconcat (lambda (fts) (concat " NOT " fts)) unwanted ""))))

(cl-defmethod gnus-search-run-search ((_engine nnmatrix-search-engine) server query groups)
  "Return the articles of SERVER that QUERY finds, in GROUPS if non-nil."
  (gnus-open-server server)
  (let* ((method (gnus-server-to-method server))
         (store (or (nnmatrix--store (cadr method))
                    (user-error "Nnmatrix: %s is not open" server)))
         (parsed (or (alist-get 'parsed-query query)
                     (gnus-search-parse-query (let ((raw (alist-get 'query query)))
                                                (if (consp raw) (car raw) raw)))))
         (groups (mapcar #'gnus-group-real-name groups))
         (ids (cl-loop for expression in (flatten-list (list parsed))
                       when (stringp expression)
                       when (nnmatrix-event-from-message-id expression) collect it))
         (limit (alist-get 'limit query))
         (rows (if ids
                   ;; By Message-ID, as Gnus looks for a thread.
                   (cl-loop for id in ids
                            for place = (nnmatrix-store-number store id)
                            when (and place (or (null groups) (member (car place) groups)))
                            collect (list (car place) (cdr place) -1.0))
                 (nnmatrix-store-search store (nnmatrix-search--query parsed) groups))))
    (when (and (numberp limit) (> (length rows) limit))
      (setq rows (seq-take (sort rows (lambda (a b) (< (nth 2 a) (nth 2 b)))) limit)))
    (vconcat (mapcar (pcase-lambda (`(,group ,number ,rank))
                       (vector (gnus-group-full-name group method) number
                               (max 1 (round (* -100 (or rank 0))))))
                     rows))))

(setf (alist-get 'nnmatrix gnus-search-default-engines) 'nnmatrix-search-engine)

;;;; What a query finds

(defun nnmatrix-search--check (query expression)
  "Signal an error if EXPRESSION, parsed of QUERY, is one the engine ignores.
It would find more than was asked for.  The engine itself lets it
pass: Gnus may be asking other servers the same, which know it."
  (pcase expression
    ((or (pred stringp) 'and))
    (`(,(or 'or 'not) . ,(and (pred consp) expressions))
     (dolist (expression expressions)
       (nnmatrix-search--check query expression)))
    (`(,_ . ,(pred stringp)))
    (_ (user-error "Nnmatrix: Searches know no dates, parentheses or \"near\": %s" query))))

(defun nnmatrix-search--servers ()
  "Return the names Gnus has for the open servers, one for each account."
  (or (mapcar (lambda (entry) (concat "nnmatrix:" (car entry)))
              (cl-remove-duplicates nnmatrix--servers :key #'cdr :from-end t))
      (user-error "Nnmatrix: No server is open; start Gnus first")))

(defun nnmatrix-search--specs (query)
  "Return what `gnus-search-run-query' takes to search all rooms for QUERY."
  `((search-query-spec (query . ,query))
    (search-group-spec ,@(mapcar #'list (nnmatrix-search--servers)))))

(defun nnmatrix-search-articles (query)
  "Return the articles QUERY finds, as (GROUP . NUMBER)s, the newest first.
GROUP is a full name.  All open servers are searched.  Signal a
`user-error' if QUERY asks for what the engine cannot do."
  (dolist (expression (gnus-search-parse-query query))
    (nnmatrix-search--check query expression))
  (let ((found (cl-loop
                for hit across (gnus-search-run-query (nnmatrix-search--specs query))
                for group = (aref hit 0)
                for number = (aref hit 1)
                for message = (cdr (nnmatrix-article-message group number))
                when message collect (cons (nnmatrix-message-ts message) (cons group number)))))
    (mapcar #'cdr (sort found (lambda (a b)
                                (if (= (car a) (car b))
                                    (> (cddr a) (cddr b))
                                  (> (car a) (car b))))))))

(defun nnmatrix-search--terms (expressions)
  "Return the words and phrases EXPRESSIONS, a parsed query, look for in messages.
Not those of senders or rooms, nor those that should not be there."
  (mapcan (lambda (expression)
            (pcase expression
              ((pred stringp) (list expression))
              (`(or . ,(and (pred consp) either)) (nnmatrix-search--terms either))
              (`(,(or 'text 'body 'subject) . ,(and (pred stringp) text)) (list text))))
          expressions))

(defun nnmatrix-search-regexp (query)
  "Return a regexp of the words QUERY looks for in messages, or nil if of none.
As the index knows words: whole unless they end in *, their accents
and what is between them ignored; ideographs and kana one by one.
Letter case is for the caller to ignore."
  (let ((regexps
         (cl-loop
          for term in (nnmatrix-search--terms (gnus-search-parse-query query))
          for plain = (replace-regexp-in-string "[\u0300-\u036f]+" "" (string-glyph-decompose term))
          for words = (split-string plain "[^[:alnum:]]+" t)
          for edge = (if (string-match-p "[\u2e80-\u9fff\uac00-\ud7af]" plain) "" "\\b")
          when words
          collect (concat edge (mapconcat #'char-fold-to-regexp words "[^[:alnum:]]+")
                          (if (string-suffix-p "*" term) "" edge)))))
    (and regexps (string-join regexps "\\|"))))

;;;; Searching all rooms

(defvar nnmatrix-search-history nil
  "Queries of `nnmatrix-search' made before.")

(defvar-local nnmatrix-search-query nil
  "The query this buffer shows what it finds of.
`nnmatrix-search' offers it there, to be edited.")

(defun nnmatrix-search--read ()
  "Ask for a query; where what one finds is shown, that to be edited."
  (let ((gnus-search-expandable-keys '("from" "room" "text")))
    (minibuffer-with-setup-hook
        (lambda ()
          (add-hook 'completion-at-point-functions #'gnus-search--complete-key-data nil t))
      (read-from-minibuffer "Search Matrix (from: room: \"a phrase\" begin* or not): "
                            nnmatrix-search-query gnus-search-minibuffer-map
                            nil 'nnmatrix-search-history))))

(defun nnmatrix-search-display-summary (query)
  "Show what QUERY finds in a summary, as Gnus's own searches do."
  (gnus-group-read-ephemeral-search-group nil (nnmatrix-search--specs query))
  (when (derived-mode-p 'gnus-summary-mode)
    (setq nnmatrix-search-query query)))

;;;###autoload
(defun nnmatrix-search (query)
  "Show the messages of all rooms that QUERY finds.
All words must be in a message, its sender's name or its room's.
QUERY is in Gnus's language: from:NAME, room:NAME, \"a phrase\",
begin*, A or B, not A.  What is stored is searched, encrypted rooms
too; older messages are on the homeserver until they are fetched, as
by `nnmatrix-summary-older'.

`nnmatrix-search-display-function' shows them."
  (interactive (progn (nnmatrix-search--require)
                      (list (nnmatrix-search--read))))
  (nnmatrix-search--require)
  (when (string-blank-p query)
    (user-error "Nnmatrix: Nothing to search for"))
  (unless (nnmatrix-search-articles query)
    (user-error "Nnmatrix: No message found: %s" query))
  (funcall nnmatrix-search-display-function query))

(defun nnmatrix-search--require ()
  "Signal an error unless there is a server to search."
  (require 'nnmatrix)
  (nnmatrix-search--servers))

(provide 'nnmatrix-search)

;;; nnmatrix-search.el ends here
