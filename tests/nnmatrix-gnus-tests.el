;;; nnmatrix-gnus-tests.el --- Tests of nnmatrix in a running Gnus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'nnmatrix)
(require 'nnmatrix-test-lib)

(defun nnmatrix-gnus-tests--fill (store)
  "Give STORE a group chat of two conversations and a direct chat."
  (let ((hour 3600000) (base 1750000000000))
    (nnmatrix-test-sync
     store (nnmatrix-test-room "!f" :name "Family" :state (list (nnmatrix-test-member "@al:x" "Al")
                                                                (nnmatrix-test-member "@bo:x" "王 (Slack)"))
                               :prev-batch "p1" :timeline (list (nnmatrix-test-message 1 :ts base :body "Dinner?"))))
    (nnmatrix-test-sync store (nnmatrix-test-room "!d" :name "Di" :dm t :timeline
                                                  (list (nnmatrix-test-message 10 :ts (+ base 1000) :sender "@di:x" :body "Hi"))))
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!f" :name "Family" :count 4 :timeline
            (list (nnmatrix-test-message 2 :ts (+ base 60000) :sender "@bo:x" :body "Yes, at 7\nBring wine")
                  (nnmatrix-test-message 3 :ts (+ base 120000) :body "ok")
                  (nnmatrix-test-message 4 :ts (+ base (* 20 hour)) :body "That was nice")
                  (nnmatrix-test-message 5 :ts (+ base (* 21 hour)) :sender "@bo:x" :body "ok"))))
    (nnmatrix-test-sync store (nnmatrix-test-room "!d" :name "Di" :dm t :count 1 :timeline
                                                  (list (nnmatrix-test-message 11 :ts (+ base 130000) :sender "@di:x" :body "ok"))))))

(defun nnmatrix-gnus-tests--unread (group)
  "Return how many unread articles Gnus counts in GROUP."
  (gnus-group-unread (concat "nnmatrix+x:" group)))

(ert-deftest nnmatrix-gnus-groups-and-threads ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    ;; Found and subscribed by Gnus itself, with the right count.
    (should (gnus-get-info "nnmatrix+x:matrix"))
    (should (= 5 (nnmatrix-gnus-tests--unread "matrix")))
    ;; Unread only: the conversation's first message, read, is shown for
    ;; what hangs from it.  Those that say "ok" are no thread.
    (nnmatrix-test-enter "matrix")
    (should (equal (nnmatrix-test-summary)
                   '("[Family] Dinner?" "+-> [Family] Yes, at 7" "\\-> [Family] ok"
                     "[Family] That was nice" "\\-> [Family] ok"
                     ;; What one message answers is not shown: nothing is loose.
                     "ok")))
    (with-current-buffer gnus-summary-buffer (gnus-summary-exit))
    ;; Looked at, nothing is read.
    (should (= 5 (length (nnmatrix-store-unread store "matrix"))))
    (should-not nnmatrix-test-requests)))

(ert-deftest nnmatrix-gnus-for-other-programs ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (should (equal (nnmatrix-room-articles (cdar nnmatrix-sessions) "!f" 2)
                   '("nnmatrix+x:matrix" 1000005 1000006)))
    (pcase-let ((`(,session . ,message) (nnmatrix-article-message "nnmatrix+x:matrix" 1000003)))
      (should (eq session (cdar nnmatrix-sessions)))
      (should (equal "$2" (nnmatrix-message-event-id message))))
    (should-not (nnmatrix-article-message "nnmatrix+x:matrix" 1))
    ;; The hook runs when something has changed, and only then.
    (let* ((runs 0) (nnmatrix-refresh-hook (list (lambda () (cl-incf runs)))))
      (nnmatrix-store-take-changed store)
      (nnmatrix--refresh)
      (should (= runs 0))
      (nnmatrix-test-sync store (nnmatrix-test-room "!f" :name "Family" :timeline (nnmatrix-test-messages 40 40)))
      (nnmatrix--refresh)
      (should (= runs 1))
      (should (memql 1000008 (gnus-list-of-unread-articles "nnmatrix+x:matrix"))))))

(ert-deftest nnmatrix-gnus-missing-images ()
  "What cannot wait gets a button for an image, which is fetched later."
  (nnmatrix-test-with-gnus store
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!f" :name "Family" :timeline
            '(((event_id . "$1") (type . "m.room.message") (sender . "@al:x") (origin_server_ts . 1000)
               (content (msgtype . "m.image") (body . "cat.png") (url . "mxc://x/cat")
                        (info (mimetype . "image/png") (size . 4)))))))
    (let ((nnmatrix-media-directory (expand-file-name "media/" nnmatrix-directory))
          (missing nil) (kept nil))
      (cl-flet ((article ()
                  (nnmatrix-request-article 1000001 "matrix" "x")
                  (with-current-buffer nntp-server-buffer (buffer-string))))
        (let ((nnmatrix-missing-image-function (lambda (&rest args) (push args missing))))
          (should (string-search "message/external-body" (article)))
          (should (equal missing (list (list (cdar nnmatrix-sessions) "mxc://x/cat"))))
          (should-not nnmatrix-test-requests)
          (setq nnmatrix-test-answers (list (cons "media/download/x/cat" (lambda (&rest _) "data"))))
          (nnmatrix-fetch-media-later (cdar nnmatrix-sessions) "mxc://x/cat" (lambda () (setq kept t)))
          (should kept)
          ;; Kept now: shown, and not missing.
          (should (string-search "Content-Type: image/png" (article)))
          (should (= 1 (length missing))))))))

(ert-deftest nnmatrix-gnus-image-before-the-connection ()
  "An image of a message shown as Gnus starts is shown, or fetched later."
  (nnmatrix-test-with-gnus store
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!f" :name "Family" :timeline
            '(((event_id . "$1") (type . "m.room.message") (sender . "@al:x") (origin_server_ts . 1000)
               (content (msgtype . "m.image") (body . "cat.png") (url . "mxc://x/cat")
                        (info (mimetype . "image/png") (size . 4)))))))
    (let* ((session (cdar nnmatrix-sessions)) (missing nil) (connected 0) (article nil)
           (nnmatrix-test-answers (list (cons "media/download/x/cat" (lambda (&rest _) "data")))))
      (cl-letf (((symbol-function 'nnmatrix-connect)
                 (lambda (_) (cl-incf connected) (setf (nnmatrix-session-connected-p session) t)))
                (article
                 (lambda ()
                   (nnmatrix-request-article 1000001 "matrix" "x")
                   (with-current-buffer nntp-server-buffer (buffer-string)))))
        (setf (nnmatrix-session-connected-p session) nil)
        ;; What cannot wait is told of it, and nobody waits.
        (let ((nnmatrix-missing-image-function (lambda (&rest args) (push args missing))))
          (nnmatrix--connect-soon session)
          (should (string-search "message/external-body" (funcall article)))
          (should (equal missing (list (list session "mxc://x/cat"))))
          (should (= connected 0)))
        ;; Gnus waits for the connection that is about to be made.
        (should (string-search "Content-Type: image/png" (funcall article)))
        (should (= connected 1))
        (should-not (nnmatrix-session-connect-timer session))
        ;; Disconnected on purpose, it stays so.
        (setf (nnmatrix-session-connected-p session) nil)
        (should (string-search "message/external-body" (funcall article)))
        (should (= connected 1))))))

(ert-deftest nnmatrix-gnus-names-survive ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (nnmatrix-test-enter "matrix" t)
    (with-current-buffer gnus-summary-buffer
      (should (string-match-p "|王 (Slack)|1000003|" (buffer-string))))))

(ert-deftest nnmatrix-gnus-article ()
  (nnmatrix-test-with-gnus store
    (progn
      (nnmatrix-gnus-tests--fill store)
      (nnmatrix-test-sync store (nnmatrix-test-room
                                 "!f" :name "Family" :timeline
                                 (list (nnmatrix-test-reaction 6 "$2" "👍" "@al:x")
                                       (nnmatrix-test-message
                                        7 :ts 1760000000000 :body "bold é"
                                        :content '((format . "org.matrix.custom.html")
                                                   (formatted_body . "<b>bold</b> é")))))))
    (nnmatrix-test-enter "matrix" t)
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-goto-subject 1000003)
      (gnus-summary-select-article)
      (with-current-buffer gnus-article-buffer
        (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
               ;; Folded to the width of a window, which has ten columns here.
               (head (replace-regexp-in-string "\n " " " text)))
          (should (string-match-p "^From: \"?王 (Slack)\"? <bo@x\\.matrix\\.invalid>" head))
          (should (string-match-p "^Subject: \\[Family\\] Yes, at 7$" head))
          (should (string-match-p "Yes, at 7\nBring wine\n\n👍 Al" text))))
      ;; As asked for by its Message-ID.
      (should (equal (nnmatrix-request-article "<2@matrix.invalid>" "matrix" "x") '("matrix" . 1000003)))
      (with-current-buffer nntp-server-buffer
        (goto-char (point-min))
        (should (re-search-forward "^References: <1@matrix\\.invalid>$" nil t))
        (should (re-search-forward "^X-Matrix-Room: Family (!f)$" nil t)))
      (let ((mm-discouraged-alternatives '("text/html")))
        (gnus-summary-goto-subject 1000008)
        (gnus-summary-select-article nil t)
        (with-current-buffer gnus-article-buffer
          (should (string-match-p "bold é" (buffer-string)))))
      (should-not (nnmatrix-request-article "<nope@matrix.invalid>" "matrix" "x"))
      (should (string-match-p "No such message" (nnmatrix-status-message "x"))))))

(ert-deftest nnmatrix-gnus-notes ()
  "Redacted messages keep their text; gaps say so."
  (nnmatrix-test-with-gnus store
    (progn
      (nnmatrix-gnus-tests--fill store)
      (nnmatrix-test-sync store (nnmatrix-test-room
                                 "!f" :name "Family" :timeline
                                 `(((event_id . "$20") (type . "m.room.redaction") (sender . "@al:x")
                                    (origin_server_ts . 1750000000000) (content (redacts . "$3") (reason . "typo")))
                                   ,(nnmatrix-test-message 21))))
      (nnmatrix-test-sync store (nnmatrix-test-room "!f" :name "Family" :limited t
                                                    :timeline (nnmatrix-test-messages 30 30)))
      (nnmatrix-store-fill store "!f" (nnmatrix-test-messages 30 30) "t"))
    (cl-flet ((article (id)
                (nnmatrix-request-article id "matrix" "x")
                (with-current-buffer nntp-server-buffer
                  (let ((text (buffer-string)))
                    (if (string-match "^Content-Transfer-Encoding: base64\n\n\\([^ ]+\\)" text)
                        (concat text (decode-coding-string (base64-decode-string (match-string 1 text)) 'utf-8))
                      text)))))
      (should (string-match-p "\n\\[Redacted by Al, .*: typo\\]\n\nok\n" (article "<3@matrix.invalid>")))
      (should (string-match-p "Messages are missing before this one" (article "<30@matrix.invalid>")))
      (should-not (string-match-p "missing" (article "<2@matrix.invalid>"))))))

(ert-deftest nnmatrix-gnus-reading-and-receipts ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (setq nnmatrix-test-answers (list (cons "read_markers" #'ignore)))
    (nnmatrix-test-enter "matrix")
    (with-current-buffer gnus-summary-buffer
      (dolist (article '(1000003 1000004 1000005))
        (gnus-summary-mark-article article gnus-del-mark))
      (gnus-summary-exit))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000006 1000007)))
    (should (= 2 (nnmatrix-gnus-tests--unread "matrix")))
    ;; The rooms have something unread left: nothing is sent.
    (should-not nnmatrix-test-requests)
    (nnmatrix-test-enter "matrix")
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-mark-article 1000006 gnus-ticked-mark)
      (gnus-summary-exit))
    ;; A ticked one is read, and stays ticked.
    (should (equal (mapcar #'car nnmatrix-test-requests) '("rooms/%21f/read_markers")))
    (should (equal (plist-get (cdar nnmatrix-test-requests) :data)
                   '((m.fully_read . "$5") (m.read . "$5"))))
    (should (equal (cdr (assq 'tick (gnus-info-marks (gnus-get-info "nnmatrix+x:matrix")))) '(1000006)))
    ;; Marked unread again.
    (nnmatrix-test-enter "matrix" t)
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-mark-article 1000003 gnus-unread-mark)
      (gnus-summary-exit))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003 1000007)))
    ;; Catching up from the group buffer says so, too.
    (setq nnmatrix-test-requests nil)
    (with-current-buffer gnus-group-buffer
      (gnus-group-catchup "nnmatrix+x:matrix"))
    (should-not (nnmatrix-store-unread store "matrix"))
    (should (equal (mapcar #'car nnmatrix-test-requests) '("rooms/%21d/read_markers")))))

(ert-deftest nnmatrix-gnus-news-arrive-by-themselves ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (nnmatrix-store-take-changed store)
    (nnmatrix-test-sync store (nnmatrix-test-room "!d" :name "Di" :dm t :timeline
                                                  (list (nnmatrix-test-message 12 :sender "@di:x"))))
    (nnmatrix--refresh)
    (should (= 6 (nnmatrix-gnus-tests--unread "matrix")))
    (with-current-buffer gnus-group-buffer
      (should (string-match-p "^ +6: nnmatrix\\+x:matrix" (buffer-string))))
    ;; A group Gnus has not seen.
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!w" :name "Wei" :count 1 :timeline (nnmatrix-test-messages 40 41)
            :state '(((event_id . "$b") (type . "m.bridge") (state_key . "x") (sender . "@b:x") (origin_server_ts . 1)
                      (content (protocol (id . "whatsapp") (displayname . "WhatsApp")))))))
    (nnmatrix--refresh)
    (should (gnus-get-info "nnmatrix+x:whatsapp"))
    (should (= 1 (nnmatrix-gnus-tests--unread "whatsapp")))
    (with-current-buffer gnus-group-buffer
      (should (string-match-p "^ +1: nnmatrix\\+x:whatsapp" (buffer-string))))))

(ert-deftest nnmatrix-gnus-read-elsewhere-while-open ()
  "What is read elsewhere while its summary is open stays read."
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (setq nnmatrix-test-answers (list (cons "read_markers" #'ignore)))
    (nnmatrix-test-enter "matrix")
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!f" "$3"))
    (nnmatrix--refresh)
    (with-current-buffer gnus-group-buffer (gnus-group-get-new-news))
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-mark-article 1000005 gnus-del-mark)
      (gnus-summary-exit))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000006 1000007)))
    ;; And Gnus learns of it after that.
    (with-current-buffer gnus-group-buffer (gnus-group-get-new-news))
    (should (= 2 (nnmatrix-gnus-tests--unread "matrix")))))

(ert-deftest nnmatrix-gnus-told-once-left ()
  "What changed while a group was open, Gnus is told once it is left.
Here, my message reads what came before it."
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (setq nnmatrix-test-answers (list (cons "read_markers" #'ignore)))
    (nnmatrix-test-enter "matrix")
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!f" :timeline (list (nnmatrix-test-message 6 :sender "@me:x"))))
    (nnmatrix--refresh)
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-exit))
    (should (timerp nnmatrix--refresh-timer))
    (cancel-timer nnmatrix--refresh-timer)
    (nnmatrix--refresh)
    ;; Di's last.
    (should (equal (nnmatrix-store-unread store "matrix") '(1000007)))
    (should (= 1 (nnmatrix-gnus-tests--unread "matrix")))))

(ert-deftest nnmatrix-gnus-older-messages ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (setq nnmatrix-test-answers
          (list (cons "/messages"
                      (lambda (_endpoint &rest arguments)
                        (should (equal (cadr (assoc "from" (plist-get arguments :params))) "p1"))
                        ;; The newest first, as the homeserver sends them.
                        `((chunk . ,(vconcat (reverse (list (nnmatrix-test-message 100 :ts 1749999000000 :body "Anyone home?")
                                                            (nnmatrix-test-message 101 :ts 1749999900000 :body "Me")))))
                          (start . "p1"))))))
    (nnmatrix-test-enter "matrix")
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-goto-subject 1000004)
      (nnmatrix-summary-older 1)
      (should (= 1000004 (gnus-summary-article-number))))
    ;; The conversation began before: one thread, with its true beginning.
    (should (equal (seq-take (nnmatrix-test-summary) 5)
                   '("[Family] Anyone home?" "+-> [Family] Me" "+-> [Family] Dinner?"
                     "+-> [Family] Yes, at 7" "\\-> [Family] ok")))
    (with-current-buffer gnus-summary-buffer
      ;; They are read, and leaving changes nothing.
      (should (= (gnus-summary-article-mark 1000000) gnus-ancient-mark))
      (gnus-summary-exit))
    (should (= 5 (length (nnmatrix-store-unread store "matrix"))))
    (should (= 5 (nnmatrix-gnus-tests--unread "matrix")))))

(ert-deftest nnmatrix-gnus-refer-thread ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (nnmatrix-store-mark store "matrix" 1000003 1000003 t)
    (nnmatrix-test-enter "matrix")
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-goto-subject 1000004)
      (gnus-summary-refer-thread)
      (should (member "+-> [Family] Yes, at 7" (nnmatrix-test-summary))))))

(ert-deftest nnmatrix-gnus-images-and-files ()
  (nnmatrix-test-with-gnus store
    (progn
      (nnmatrix-gnus-tests--fill store)
      (nnmatrix-test-sync
       store (nnmatrix-test-room
              "!d" :name "Di" :dm t :timeline
              (list (nnmatrix-test-message 50 :body "cat.png" :content
                                           '((url . "mxc://x/cat") (info (mimetype . "image/png") (size . 3))))
                    (nnmatrix-test-message 51 :body "Thesis é.pdf" :content
                                           '((url . "mxc://x/pdf") (info (mimetype . "application/pdf") (size . 2000000)))))))
      ;; The test's messages are texts; these two are not.
      (nnmatrix-store--execute store "UPDATE event SET content = REPLACE(content, 'm.text', 'm.image') WHERE eid = '$50'")
      (nnmatrix-store--execute store "UPDATE event SET content = REPLACE(content, 'm.text', 'm.file') WHERE eid = '$51'"))
    (setq nnmatrix-test-answers (list (cons "media/download/x/\\(cat\\|pdf\\)"
                                            (lambda (endpoint &rest _) (if (string-suffix-p "cat" endpoint) "PNG" "%PDF")))))
    ;; The image comes with the message, not with its head.
    (nnmatrix-request-head "<50@matrix.invalid>" "matrix" "x")
    (should-not nnmatrix-test-requests)
    (nnmatrix-request-article "<50@matrix.invalid>" "matrix" "x")
    (with-current-buffer nntp-server-buffer
      (should (string-match-p (concat "^Content-Type: image/png; name=\"?cat\\.png\"?\n\\(?:.*\n\\)*\n" (base64-encode-string "PNG"))
                              (buffer-string))))
    ;; The file only when asked for.
    (setq nnmatrix-test-requests nil)
    (nnmatrix-test-enter "matrix" t)
    (with-current-buffer gnus-summary-buffer
      (gnus-summary-goto-subject 1000009)
      (gnus-summary-select-article)
      (should-not nnmatrix-test-requests)
      (with-current-buffer gnus-article-buffer
        (let* ((handle (cl-loop for (_ . handle) in gnus-article-mime-handle-alist
                                when (equal (mm-handle-media-type handle) "message/external-body") return handle))
               (file (make-temp-file "nnmatrix-test")))
          (should (equal (mail-content-type-get (mm-handle-disposition handle) 'filename) "Thesis é.pdf"))
          (unwind-protect
              (progn
                (mm-save-part-to-file handle file)
                (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "%PDF")))
            (delete-file file))
          (should (equal (mapcar #'car nnmatrix-test-requests) '("media/download/x/pdf"))))))))

(ert-deftest nnmatrix-gnus-image-that-fails-is-a-button ()
  (nnmatrix-test-with-gnus store
    (progn
      (nnmatrix-test-sync store (nnmatrix-test-room "!d" :timeline
                                                    (list (nnmatrix-test-message 50 :body "cat.png" :content
                                                                                 '((url . "mxc://x/cat") (info (mimetype . "image/png")))))))
      (nnmatrix-store--execute store "UPDATE event SET content = REPLACE(content, 'm.text', 'm.image')"))
    (setq nnmatrix-test-answers (list (cons "media" (lambda (&rest _) (signal 'nnmatrix-error '("gone" nil))))))
    (should (nnmatrix-request-article "<50@matrix.invalid>" "matrix" "x"))
    (with-current-buffer nntp-server-buffer
      (should (string-search "message/external-body" (buffer-string))))))

(ert-deftest nnmatrix-gnus-search ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (cl-flet ((found (query)
                (sort (mapcar (lambda (hit) (aref hit 1))
                              (gnus-search-run-search (gnus-search-server-to-engine "nnmatrix:x") "nnmatrix:x"
                                                      (gnus-search-prepare-query `((query . ,query))) nil))
                      #'<)))
      (should (equal (found "dinner") '(1000001)))
      (should (equal (found "ok") '(1000004 1000006 1000007)))
      (should (equal (found "ok from:di") '(1000007)))
      (should (equal (found "ok not from:di") '(1000004 1000006)))
      (should (equal (found "dinner or wine") '(1000001 1000003)))
      (should (equal (found "\"bring wine\"") '(1000003)))
      (should (equal (found "din*") '(1000001)))
      (should (equal (found "from:王") '(1000003 1000006)))
      (should (equal (found "room:family nice") '(1000005)))
      (should (equal (found "subject:nice") '(1000005)))
      (should-not (found "wine dinner")))))

(ert-deftest nnmatrix-gnus-search-articles ()
  "What a query finds, the newest first; what the engine would ignore is refused."
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (cl-flet ((found (query) (mapcar #'cdr (nnmatrix-search-articles query))))
      (should (equal (found "ok") '(1000006 1000007 1000004)))
      (should (equal (found "ok and from:di") '(1000007)))
      (should (equal (nnmatrix-search-articles "dinner") '(("nnmatrix+x:matrix" . 1000001))))
      (should-not (found "wine dinner"))
      (dolist (query '("ok since:2026-01-01" "(ok or wine) from:di" "ok near wine"
                       "ok or since:2026-01-01" "ok not since:2026-01-01"))
        (should-error (found query) :type 'user-error)))
    ;; Two servers of one account find its messages once.
    (push (cons "y" (cdar nnmatrix--servers)) nnmatrix--servers)
    (should (= 1 (length (nnmatrix-search--servers)))))
  (let ((nnmatrix--servers nil))
    (should-error (nnmatrix-search "ok") :type 'user-error)))

(ert-deftest nnmatrix-gnus-search-command ()
  "The display function is given a query that finds something."
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (let* ((shown nil)
           (nnmatrix-search-display-function (lambda (query) (push query shown))))
      (nnmatrix-search "ok")
      (should-error (nnmatrix-search "xylophone") :type 'user-error)
      (should-error (nnmatrix-search " ") :type 'user-error)
      (should (equal shown '("ok"))))
    (nnmatrix-search "ok")
    (should (derived-mode-p 'gnus-summary-mode))
    (should (= 3 (length gnus-newsgroup-data)))
    ;; There, the query is offered to be edited.
    (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (_ initial &rest _) initial)))
      (should (equal (nnmatrix-search--read) "ok")))
    (gnus-summary-exit)))

(ert-deftest nnmatrix-gnus-search-regexp ()
  "Words are highlighted as the index knows them."
  (cl-flet ((matches (query string)
              (let ((case-fold-search t) (regexp (nnmatrix-search-regexp query)))
                (and regexp (string-match regexp string) (match-string 0 string)))))
    (should (equal (matches "crepes" "Two Crêpes") "Crêpes"))
    (should (equal (matches "crêpes" "two crepes") "crepes"))
    (should-not (matches "pan" "pancake"))
    (should (equal (matches "pan*" "a pancake") "pan"))
    (should (equal (matches "\"bring wine\"" "Bring, wine") "Bring, wine"))
    (should (equal (matches "晚上" "今天晚上") "晚上"))
    (should (equal (matches "tea or text:wine" "no wine") "wine"))
    (should-not (nnmatrix-search-regexp "from:di room:family"))
    (should-not (matches "ok not wine" "wine"))))

(ert-deftest nnmatrix-gnus-not-logged-in ()
  (let ((nnmatrix-sessions nil) (nnmatrix-sync--sessions-read nil)
        (nnmatrix-sessions-file "/nonexistent/sessions.eld"))
    (should-not (nnmatrix-open-server "x"))
    (should (string-match-p "nnmatrix-login" (nnmatrix-status-message "x")))))

(ert-deftest nnmatrix-gnus-new-store-forgets-ticks ()
  (nnmatrix-test-with-gnus store
    (nnmatrix-gnus-tests--fill store)
    (let ((info (gnus-get-info "nnmatrix+x:matrix")))
      (setf (gnus-info-marks info) '((tick 1000002)))
      (nnmatrix-request-update-info "matrix" info "x")
      (should (gnus-info-marks info))
      (setf (nnmatrix-store-epoch store) "other")
      (nnmatrix-request-update-info "matrix" info "x")
      (should-not (gnus-info-marks info)))))

(provide 'nnmatrix-gnus-tests)

;;; nnmatrix-gnus-tests.el ends here
