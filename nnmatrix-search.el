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

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'gnus)
(require 'gnus-search)

(require 'nnmatrix-event)
(require 'nnmatrix-store)

(declare-function nnmatrix--store "nnmatrix")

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

(provide 'nnmatrix-search)

;;; nnmatrix-search.el ends here
