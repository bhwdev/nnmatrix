;;; nnmatrix-post-tests.el --- Tests for nnmatrix-post  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'nnmatrix)
(require 'nnmatrix-test-lib)

(defun nnmatrix-post-tests--fill (store)
  "Give STORE two rooms, one with a thread."
  (nnmatrix-test-sync
   store (nnmatrix-test-room "!f:x" :name "Family" :state (list (nnmatrix-test-member "@al:x" "Al Gore")
                                                                (nnmatrix-test-member "@bo:x" "Al"))
                             :timeline (list (nnmatrix-test-message 1) (nnmatrix-test-message 2)
                                             (nnmatrix-test-message 3 :thread "$1")
                                             (nnmatrix-test-message 4 :thread "$1")
                                             (nnmatrix-test-message 5)
                                             (nnmatrix-test-message 6 :sender "@me:x" :body "mine")
                                             (nnmatrix-test-message 7))))
  (nnmatrix-test-sync store (nnmatrix-test-room "!w:x" :name "Work" :timeline (nnmatrix-test-messages 20 20))))

(defmacro nnmatrix-post-tests--with-draft (store number command &rest body)
  "Evaluate BODY in the draft COMMAND makes of article NUMBER, with STORE and Gnus."
  (declare (indent 3) (debug t))
  `(nnmatrix-test-with-gnus ,store
     (nnmatrix-post-tests--fill ,store)
     (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) '((event_id . "$new"))))))
     (nnmatrix-test-enter "matrix" t)
     (set-buffer gnus-summary-buffer)
     (gnus-summary-goto-subject ,number)
     ,command
     ,@body))

(defun nnmatrix-post-tests--send (text)
  "Send TEXT from the draft in the current buffer; return the content sent, if any."
  (let ((nnmatrix-sending t))
    (goto-char (point-max))
    (insert text)
    (message-send)
    (plist-get (cdar nnmatrix-test-requests) :data)))

(ert-deftest nnmatrix-post-is-off-by-default ()
  (should-not (default-value 'nnmatrix-sending))
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (goto-char (point-max))
    (insert "Hi")
    (message-send)
    (should-not nnmatrix-test-requests)
    ;; The draft is still one.
    (should (buffer-modified-p))
    (should (string-match-p "nnmatrix-sending" (nnmatrix-status-message "x")))))

(ert-deftest nnmatrix-post-draft ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (let ((text (buffer-string)))
      (should (string-match-p "^X-Matrix-Room: Family (!f:x)$" text))
      (should (string-match-p "^From: .*<me@x\\.matrix\\.invalid>$" text))
      (should (string-match-p "^Newsgroups: matrix$" text))
      (should-not (string-match-p "^\\(Gcc\\|To\\|Cc\\):" text))
      (should-not (string-search "Elsewhere" text))
      (should (string-match-p "\n--text follows this line--\n+\\'" text))
      (should (nnmatrix-draft-p)))))

(ert-deftest nnmatrix-post-reply-by-mail-is-a-followup ()
  (nnmatrix-post-tests--with-draft store 1000007 (let ((gnus-confirm-mail-reply-to-news nil)) (gnus-summary-reply nil))
    (should (string-match-p "^Newsgroups: matrix$" (buffer-string)))
    (should-not (string-match-p "^To:" (buffer-string)))
    (should (equal "Hi" (nnmatrix-get (nnmatrix-post-tests--send "Hi") 'body)))
    (should (string-match-p "\\`rooms/%21f%3Ax/send/m\\.room\\.message/nnmatrix-" (caar nnmatrix-test-requests)))))

(ert-deftest nnmatrix-post-answer-to-the-latest-is-plain ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (let ((content (nnmatrix-post-tests--send "A line well over seventy-nine characters, which Usenet would have asked about; not here.")))
      (should-not (assq 'm.relates_to content))
      (should-not (assq 'formatted_body content))
      (should (equal (nnmatrix-get content 'm.mentions 'user_ids) [])))))

(ert-deftest nnmatrix-post-answer-to-another-is-a-reply ()
  (nnmatrix-post-tests--with-draft store 1000002 (gnus-summary-followup nil)
    (let ((content (nnmatrix-post-tests--send "No")))
      (should (equal (alist-get 'm.relates_to content) '((m.in_reply_to (event_id . "$2")))))
      (should (equal (nnmatrix-get content 'm.mentions 'user_ids) ["@al:x"])))))

(ert-deftest nnmatrix-post-in-a-thread-stays-there ()
  (nnmatrix-post-tests--with-draft store 1000004 (gnus-summary-followup nil)
    (should (equal (alist-get 'm.relates_to (nnmatrix-post-tests--send "Yes"))
                   '((rel_type . "m.thread") (event_id . "$1") (is_falling_back . t) (m.in_reply_to (event_id . "$4"))))))
  ;; Answering an earlier one of it is a reply, in it.
  (nnmatrix-post-tests--with-draft store 1000003 (gnus-summary-followup nil)
    (should (equal (alist-get 'm.relates_to (nnmatrix-post-tests--send "Yes"))
                   '((rel_type . "m.thread") (event_id . "$1") (is_falling_back . :false) (m.in_reply_to (event_id . "$3")))))))

(ert-deftest nnmatrix-post-failure-keeps-the-draft-and-its-transaction ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) (signal 'nnmatrix-error '("timed out" nil))))))
    (nnmatrix-post-tests--send "Once")
    (should (buffer-modified-p))
    (should (string-search "timed out" (nnmatrix-status-message "x")))
    (let ((first (caar nnmatrix-test-requests)))
      (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) '((event_id . "$new"))))))
      (nnmatrix-post-tests--send "")
      (should-not (buffer-modified-p))
      ;; The homeserver takes the same one once.
      (should (equal first (caar nnmatrix-test-requests)))
      (should (= 2 (length nnmatrix-test-requests))))))

(ert-deftest nnmatrix-post-nothing-is-not-sent ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (nnmatrix-post-tests--send "  \n-- \nMy signature")
    (should-not nnmatrix-test-requests)))

(ert-deftest nnmatrix-post-signature-is-left-out ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (should (equal "Hi" (nnmatrix-get (nnmatrix-post-tests--send "Hi\n\n-- \nMe, of Elsewhere") 'body)))))

(ert-deftest nnmatrix-post-to-a-room-left ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (nnmatrix-test-sync store (list :id "!f:x" :membership 'leave))
    (nnmatrix-post-tests--send "Hi")
    (should-not nnmatrix-test-requests)))

(ert-deftest nnmatrix-post-new-message-asks-for-the-room ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-post-tests--fill store)
    (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) '((event_id . "$new"))))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (should (equal (sort (all-completions "" table) #'string<) '("Family" "Work")))
                 "Work")))
      (nnmatrix-compose))
    (nnmatrix-post-tests--send "Hello")
    (should (string-prefix-p "rooms/%21w%3Ax/send/" (caar nnmatrix-test-requests)))))

(ert-deftest nnmatrix-post-offers-the-rooms-it-may ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-post-tests--fill store)
    (let ((nnmatrix-offer-room-function (lambda (room) (not (equal "Work" (plist-get room :name))))))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (should (equal (all-completions "" table) '("Family")))
                   "Family")))
        (should (equal "!f:x" (plist-get (cdr (nnmatrix-read-room "Room")) :id)))))))

(ert-deftest nnmatrix-post-new-message-to-a-given-room ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-post-tests--fill store)
    (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) '((event_id . "$new"))))))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (error "It asks"))))
      (nnmatrix-compose (cdar nnmatrix-sessions) (nnmatrix-store-room store "!w:x")))
    (nnmatrix-post-tests--send "Hello")
    (should (string-prefix-p "rooms/%21w%3Ax/send/" (caar nnmatrix-test-requests)))))

;; The keys are typed, at `read-key': in batch mode the minibuffer would read
;; standard input.
(defun nnmatrix-post-tests--react (keys)
  "React to a message, typing KEYS; return the reaction sent."
  (let ((sent nil))
    (nnmatrix-test-with-gnus store
      (nnmatrix-post-tests--fill store)
      (setq nnmatrix-test-answers (list (cons "/send/" (lambda (&rest _) '((event_id . "$new"))))))
      (nnmatrix-test-enter "matrix" t)
      (set-buffer gnus-summary-buffer)
      (gnus-summary-goto-subject 1000007)
      (let ((nnmatrix-sending t)
            (read-char-choice-use-read-key t)
            (unread-command-events (listify-key-sequence keys)))
        (call-interactively #'nnmatrix-summary-react))
      (should (string-prefix-p "rooms/%21f%3Ax/send/m.reaction/" (caar nnmatrix-test-requests)))
      (setq sent (alist-get 'm.relates_to (plist-get (cdar nnmatrix-test-requests) :data))))
    (should (equal "$7" (alist-get 'event_id sent)))
    (alist-get 'key sent)))

(ert-deftest nnmatrix-post-react ()
  (should (= 9 (length (default-value 'nnmatrix-quick-reactions))))
  (should (equal "👍" (nnmatrix-post-tests--react "1")))
  (should (equal "🙏" (nnmatrix-post-tests--react "9")))
  (let ((nnmatrix-quick-reactions '("a" "b")))
    ;; A key with nothing under it asks again.
    (should (equal "b" (nnmatrix-post-tests--react "32")))))

(ert-deftest nnmatrix-post-react-with-any-emoji ()
  (let ((asked nil) (answer "rocket"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table _predicate require-match &rest _)
                 (setq asked t)
                 (should (test-completion "rocket" table))
                 (should (equal "🚀\t" (cadar (funcall (completion-metadata-get
                                                        (completion-metadata "" table nil)
                                                        'affixation-function)
                                                       '("rocket")))))
                 (should (funcall require-match answer))
                 (should-not (funcall require-match "rocke"))
                 answer)))
      (should (equal "🚀" (nnmatrix-post-tests--react "0")))
      (should asked)
      ;; One pasted, of a skin tone that has no name here.
      (setq answer "👍🏽")
      (should (equal "👍🏽" (nnmatrix-post-tests--react "0"))))))

(ert-deftest nnmatrix-post-edit-and-cancel ()
  (nnmatrix-post-tests--with-draft store 1000006 (let ((nnmatrix-sending t)) (nnmatrix-summary-edit))
    (message-goto-body)
    (should (looking-at-p "mine"))
    (delete-region (point) (point-max))
    (let ((content (nnmatrix-post-tests--send "ours")))
      (should (equal (alist-get 'm.relates_to content) '((rel_type . "m.replace") (event_id . "$6"))))
      (should (equal (nnmatrix-get content 'm.new_content 'body) "ours"))
      (should (equal (nnmatrix-get content 'body) "* ours"))))
  (nnmatrix-post-tests--with-draft store 1000006 nil
    (setq nnmatrix-test-answers (list (cons "/redact/" (lambda (&rest _) '((event_id . "$r"))))))
    (let ((nnmatrix-sending t))
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (gnus-summary-cancel-article)
        (should (string-prefix-p "rooms/%21f%3Ax/redact/%246/" (caar nnmatrix-test-requests)))
        ;; Not somebody else's.
        (setq nnmatrix-test-requests nil)
        (gnus-summary-goto-subject 1000007)
        (should-error (gnus-summary-cancel-article))
        (should-not nnmatrix-test-requests)))))

(ert-deftest nnmatrix-post-gcc-cannot-post ()
  (should-not (gnus-check-backend-function 'request-accept-article 'nnmatrix))
  (should-not (gnus-check-backend-function 'request-replace-article 'nnmatrix)))

(ert-deftest nnmatrix-post-html ()
  (should-not (nnmatrix-post--html "Just words, 1 < 2 & a_b.\nAnd a line."))
  (should (string-search "<b>bold</b>" (nnmatrix-post--html "*bold*")))
  (should (string-match-p "<blockquote>\n<p>so</p>\n</blockquote>\n\n<p>No</p>\\'" (nnmatrix-post--html (nnmatrix-post--quotes "> so\n\nNo"))))
  (should (string-search "<pre><code class=\"language-sh\">a &lt; b</code></pre>"
                         (nnmatrix-post--html "#+begin_src sh\na < b\n#+end_src"))))

(ert-deftest nnmatrix-post-mentions ()
  ;; The longest name that fits.
  (should (equal (nnmatrix-post--mentions "Hi @Al Gore, and @Al; not x@Al or @Alice"
                                          '(("Al" . "@bo:x") ("Al Gore" . "@al:x")))
                 "Hi [[https://matrix.to/#/@al:x][Al Gore]], and [[https://matrix.to/#/@bo:x][Al]]; not x@Al or @Alice"))
  (should (equal (nnmatrix-post--mentioned "<a href=\"https://matrix.to/#/@al:x\">Al</a>" "Al" '("@bo:x"))
                 '((user_ids . ["@bo:x" "@al:x"]))))
  (should (equal (nnmatrix-post--mentioned nil "@room dinner" nil) '((user_ids . []) (room . t)))))

(ert-deftest nnmatrix-post-completes-names ()
  (nnmatrix-post-tests--with-draft store 1000007 (gnus-summary-followup nil)
    (goto-char (point-max))
    (insert "Hi @Al G")
    (pcase-let ((`(,start ,end ,names . ,_) (nnmatrix-post-complete-mention)))
      (should (equal (buffer-substring start end) "Al G"))
      (should (member "Al Gore" names)))
    (insert " me@example.org")
    (delete-region (- (point) 24) (point))
    (insert "mail me@exa")
    (should-not (nnmatrix-post-complete-mention))))

(provide 'nnmatrix-post-tests)

;;; nnmatrix-post-tests.el ends here
