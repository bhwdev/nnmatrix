;;; nnmatrix-store-tests.el --- Tests for nnmatrix-store  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'nnmatrix-store)
(require 'nnmatrix-test-lib)

(ert-deftest nnmatrix-store-first-sight ()
  "A room's first messages are read but for as many as the homeserver counts."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 1 :timeline (nnmatrix-test-messages 1 3)))
    (should (equal (mapcar (lambda (g) (seq-take g 3)) (nnmatrix-store-groups store))
                   '(("matrix" 1000001 1000003))))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))
    (should (equal (nnmatrix-store-take-changed store) '("matrix")))
    (should-not (nnmatrix-store-take-changed store))))

(ert-deftest nnmatrix-store-first-sight-by-receipt ()
  "My receipt says what is unread, also where the homeserver counts nothing."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 0 :timeline (nnmatrix-test-messages 1 4))
                        :receipts (nnmatrix-test-receipt "!a" "$2"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003 1000004)))))

(ert-deftest nnmatrix-store-repeated-and-new-events ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 2)))
    ;; A new connection sends what we have again, and one more.
    (should-not (nnmatrix-test-sync store (nnmatrix-test-room "!a" :initial t :limited t
                                                              :timeline (nnmatrix-test-messages 1 3))))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2" "m3")))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))))

(ert-deftest nnmatrix-store-gap-is-filled-before-numbering ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 2)))
    (should (equal (nnmatrix-test-sync store (nnmatrix-test-room "!a" :limited t
                                                                 :timeline (nnmatrix-test-messages 7 8)))
                   '("!a")))
    (should (equal (nnmatrix-store-stale-rooms store) '("!a")))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2")))
    ;; What arrives meanwhile waits too.
    (should (equal (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 9 9)))
                   '("!a")))
    (nnmatrix-store-fill store "!a" (nnmatrix-test-messages 2 9) "t")
    (should-not (nnmatrix-store-stale-rooms store))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2" "m3" "m4" "m5" "m6" "m7" "m8" "m9")))
    ;; Only the one at the beginning is left.
    (should (equal (car (nnmatrix-store-gap store "!a")) 1))))

(ert-deftest nnmatrix-store-gap-too-wide-is-noted-and-filled-later ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :prev-batch "start"
                                                  :timeline (nnmatrix-test-messages 1 2)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :limited t :timeline (nnmatrix-test-messages 9 9)))
    (nnmatrix-store-fill store "!a" (nnmatrix-test-messages 8 9) "t8")
    (should (nnmatrix-store-gap-before-p store "$8"))
    (should-not (nnmatrix-store-gap-before-p store "$9"))
    (should-not (nnmatrix-store-gap-before-p store "$1"))
    (pcase-let ((`(,ord ,token ,first) (nnmatrix-store-gap store "!a" "$9")))
      (should (equal (list token first) '("t8" "$8")))
      ;; One page that does not reach what we have, then one that does.
      (should (= 2 (nnmatrix-store-add-older store "!a" ord (nnmatrix-test-messages 6 7) "t6"))))
    (pcase-let ((`(,ord ,token ,first) (nnmatrix-store-gap store "!a" "$9")))
      (should (equal (list token first) '("t6" "$6")))
      (should (= 3 (nnmatrix-store-add-older store "!a" ord (nnmatrix-test-messages 1 5) "t1"))))
    (should-not (nnmatrix-store-gap-before-p store "$6"))
    ;; Now the beginning.
    (should (equal (cdr (nnmatrix-store-gap store "!a" "$9")) '("start" "$1")))
    (should (equal (nnmatrix-test-order store "!a")
                   '("$1" "$2" "$3" "$4" "$5" "$6" "$7" "$8" "$9")))
    ;; Those fetched later are read, and numbered below.
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003 1000004)))
    (should (equal (seq-take (nnmatrix-store-group store "matrix") 3) '("matrix" 999996 1000004)))))

(ert-deftest nnmatrix-store-history ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :prev-batch "p" :timeline (nnmatrix-test-messages 5 6)))
    (pcase-let ((`(,ord ,token ,first) (nnmatrix-store-gap store "!a" "$5")))
      (should (equal (list ord token first) '(1 "p" "$5")))
      (nnmatrix-store-add-older store "!a" ord (nnmatrix-test-messages 3 4) "q"))
    (pcase-let ((`(,ord ,token ,first) (nnmatrix-store-gap store "!a")))
      (should (equal (list token first) '("q" "$3")))
      (nnmatrix-store-add-older store "!a" ord (nnmatrix-test-messages 1 2) nil))
    (should-not (nnmatrix-store-gap store "!a"))
    (should (equal (nnmatrix-test-order store "!a") '("$1" "$2" "$3" "$4" "$5" "$6")))
    ;; Newer ones have the higher numbers.
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2" "m3" "m4" "m5" "m6")))))

(ert-deftest nnmatrix-store-conversations ()
  (nnmatrix-test-with-store store
    (let ((hour 3600000))
      (nnmatrix-test-sync
       store (nnmatrix-test-room
              "!a" :timeline
              (list (nnmatrix-test-message 1 :ts 0)
                    (nnmatrix-test-message 2 :ts hour)
                    ;; More than eight hours later: another one.
                    (nnmatrix-test-message 3 :ts (* 10 hour))
                    ;; A reply to the old one joins it,
                    (nnmatrix-test-message 4 :ts (* 11 hour) :reply "$1")
                    ;; but the next plain message goes on with the new one.
                    (nnmatrix-test-message 5 :ts (* 12 hour))
                    (nnmatrix-test-message 6 :ts (* 12 hour) :thread "$2")
                    (nnmatrix-test-message 7 :ts (* 13 hour))))))
    (should (equal (nnmatrix-test-column store "conv") '("$1" "$1" "$3" "$1" "$3" "$2" "$3")))
    ;; The thread hangs from its root, and that from its conversation.
    (should (equal (mapcar #'nnmatrix-message-event-id
                           (nnmatrix-store-conversation-messages store "$6"))
                   '("$1" "$2" "$4" "$6")))))

(ert-deftest nnmatrix-store-history-joins-conversations ()
  "A conversation that began before what is stored gets its true beginning."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :prev-batch "p"
                               :timeline (list (nnmatrix-test-message 3 :ts 3000)
                                               (nnmatrix-test-message 4 :ts 4000 :thread "$3")
                                               (nnmatrix-test-message 5 :ts 5000))))
    (nnmatrix-store-add-older store "!a" 1 (list (nnmatrix-test-message 1 :ts 1000)
                                                 (nnmatrix-test-message 2 :ts 2000))
                              nil)
    ;; The thread's message stays in its thread.
    (should (equal (nnmatrix-test-column store "conv") '("$1" "$1" "$1" "$3" "$1")))))

(ert-deftest nnmatrix-store-edits ()
  (nnmatrix-test-with-store store
    (let ((edit (lambda (n target text sender ts)
                  (nnmatrix-test-message
                   n :ts ts :sender sender :body (concat "* " text)
                   :content `((m.new_content (msgtype . "m.text") (body . ,text))
                              (m.relates_to (rel_type . "m.replace") (event_id . ,target)))))))
      ;; One before its original, one by somebody else, and an older one last.
      (nnmatrix-test-sync store (nnmatrix-test-room
                                 "!a" :timeline
                                 (list (funcall edit 2 "$1" "second" "@al:x" 20)
                                       (nnmatrix-test-message 1 :ts 10)
                                       (funcall edit 3 "$1" "forged" "@eve:x" 30)
                                       (funcall edit 4 "$1" "first" "@al:x" 15))))
      (should (equal (nnmatrix-test-texts store "matrix") '("second")))
      (should (equal (cdr (nnmatrix-store-edited store (nnmatrix-store-message store "$1"))) 20))
      (should (equal (nnmatrix-store-search store "second") (nnmatrix-store-search store "sec*")))
      (should-not (nnmatrix-store-search store "forged"))
      ;; An edit redacted is none.
      (nnmatrix-test-sync store (nnmatrix-test-room
                                 "!a" :timeline
                                 '(((event_id . "$9") (type . "m.room.redaction") (sender . "@al:x")
                                    (origin_server_ts . 40) (redacts . "$2") (content)))))
      (should (equal (nnmatrix-test-texts store "matrix") '("first"))))))

(ert-deftest nnmatrix-store-edit-of-encrypted-must-be-encrypted ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!a" :timeline
            (list (nnmatrix-test-message 1 :unsigned `((,nnmatrix-event-marker (decrypted . t))))
                  (nnmatrix-test-message
                   2 :content '((m.new_content (msgtype . "m.text") (body . "forged"))
                                (m.relates_to (rel_type . "m.replace") (event_id . "$1")))))))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1")))))

(ert-deftest nnmatrix-store-reactions-and-redactions ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync
     store (nnmatrix-test-room
            "!a" :state (list (nnmatrix-test-member "@bo:x" "Bo"))
            :timeline
            `(,(nnmatrix-test-message 1)
              ,(nnmatrix-test-reaction 2 "$1" "👍" "@bo:x")
              ,(nnmatrix-test-reaction 3 "$1" "👍" "@cy:x")
              ,(nnmatrix-test-reaction 4 "$1" "🎉" "@cy:x")
              ((event_id . "$5") (type . "m.room.redaction") (sender . "@cy:x") (origin_server_ts . 5000)
               (content (redacts . "$4")))
              ((event_id . "$6") (type . "m.room.redaction") (sender . "@bo:x") (origin_server_ts . 6000)
               (content (redacts . "$1") (reason . "oops"))))))
    (should (equal (nnmatrix-store-reactions store "$1") '(("👍" "Bo" "@cy:x"))))
    (should (equal (nnmatrix-store-redaction store "$1") '("Bo" 6000 "oops")))
    ;; The text is kept.
    (should (equal (nnmatrix-test-texts store "matrix") '("m1")))
    (should (nnmatrix-message-redacted (nnmatrix-store-message store "$1")))))

(ert-deftest nnmatrix-store-late-decryption ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline
                               (list (nnmatrix-test-message
                                      1 :body "unable to decrypt"
                                      :unsigned `((,nnmatrix-event-marker (utd . t)))))))
    (should (eql 1 (nnmatrix-message-undecrypted (nnmatrix-store-message store "$1"))))
    (should-not (nnmatrix-store-unread store "matrix"))
    (nnmatrix-test-sync
     store (list :id "!a" :synthetic t
                 :timeline (vector `((event_id . "$repair") (type . "m.room.message") (sender . "@al:x")
                                     (origin_server_ts . 1)
                                     (content (msgtype . "m.text") (body . "hello")
                                              (m.new_content (msgtype . "m.text") (body . "hello"))
                                              (m.relates_to (rel_type . "m.replace") (event_id . "$1")))
                                     (unsigned (,nnmatrix-event-marker (repairs . "$1")))))))
    (should (equal (nnmatrix-test-texts store "matrix") '("hello")))
    (should (eql 0 (nnmatrix-message-undecrypted (nnmatrix-store-message store "$1"))))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000001)))
    (should (equal (nnmatrix-test-order store "!a") '("$1")))))

(ert-deftest nnmatrix-store-read-elsewhere ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 3 :timeline (nnmatrix-test-messages 2 4)))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000002 1000003 1000004)))
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$3"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000004)))
    ;; Marked unread in Gnus, it stays so when the same receipt comes again.
    (nnmatrix-store-mark store "matrix" 1000002 1000002 nil)
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$3"))
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$2"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000002 1000004)))
    ;; The fully-read marker does as well as a receipt.
    (nnmatrix-test-sync store nil :room-account-data
                        '(("!a" . [((type . "m.fully_read") (content (event_id . "$4")))])))
    (should-not (nnmatrix-store-unread store "matrix"))))

(ert-deftest nnmatrix-store-count-is-no-receipt ()
  "Tuwunel counts none after a receipt for any message: the receipt holds."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 2 :timeline (nnmatrix-test-messages 2 3)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 0) :receipts (nnmatrix-test-receipt "!a" "$2"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))))

(ert-deftest nnmatrix-store-receipt-for-what-a-gap-hides ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :limited t :timeline (nnmatrix-test-messages 5 6))
                        :receipts (nnmatrix-test-receipt "!a" "$4" 100000))
    (nnmatrix-store-fill store "!a" (nnmatrix-test-messages 1 6) nil)
    (should (equal (nnmatrix-store-unread store "matrix") '(1000005 1000006)))))

(ert-deftest nnmatrix-store-receipt-for-an-event-not-stored ()
  "A receipt for an event we lack counts by its time."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 2 4)))
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$unknown" 3500))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000004)))))

(ert-deftest nnmatrix-store-threaded-receipts ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 2)
                                                    (nnmatrix-test-message 3 :thread "$1")
                                                    (nnmatrix-test-message 4))))
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$4" nil "main"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))
    (nnmatrix-test-sync store nil :receipts (nnmatrix-test-receipt "!a" "$3" nil "$1"))
    (should-not (nnmatrix-store-unread store "matrix"))))

(ert-deftest nnmatrix-store-receipts-to-send ()
  "One for a room with nothing unread left, at its latest event, once."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :count 2 :timeline (list (nnmatrix-test-message 2) (nnmatrix-test-message 3)
                                                             (nnmatrix-test-reaction 4 "$1" "x" "@al:x"))))
    (nnmatrix-store-mark store "matrix" 1000002 1000002 t)
    (nnmatrix-store-acknowledge store "matrix" 1000002 1000002)
    (should-not (nnmatrix-store-receipts store))
    (nnmatrix-store-mark store "matrix" 1000003 1000003 t)
    (nnmatrix-store-acknowledge store "matrix" 1000003 1000003)
    (should (equal (nnmatrix-store-receipts store) '(("!a" . "$4"))))
    (nnmatrix-store-receipt-sent store "!a" "$4")
    (should-not (nnmatrix-store-receipts store))
    (nnmatrix-store-acknowledge store "matrix" 1000003 1000003)
    (should-not (nnmatrix-store-receipts store))
    ;; It comes back: not news, so what is marked unread since stays so.
    (nnmatrix-store-mark store "matrix" 1000003 1000003 nil)
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 0) :receipts (nnmatrix-test-receipt "!a" "$4"))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003)))))

(ert-deftest nnmatrix-store-own-messages-are-read ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 2 :sender "@me:x"))))
    (should-not (nnmatrix-store-unread store "matrix"))))

(ert-deftest nnmatrix-store-writing-reads-what-came-before ()
  "A message of mine, from any device, is a receipt for it.
Outside threads it reads what is outside them, in one the thread's.
Once nothing is left unread, that is said."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 2)
                                                    (nnmatrix-test-message 3 :thread "$1")
                                                    (nnmatrix-test-message 4))))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 5 :sender "@me:x")
                                                    (nnmatrix-test-message 6))))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000003 1000006)))
    (should-not (nnmatrix-store-receipts store))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 7 :sender "@me:x" :thread "$1"))))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000006)))
    (nnmatrix-test-sync store (nnmatrix-test-room
                               "!a" :timeline (list (nnmatrix-test-message 8 :sender "@me:x"))))
    (should-not (nnmatrix-store-unread store "matrix"))
    (should (equal (nnmatrix-store-receipts store) '(("!a" . "$8"))))
    ;; Older ones of mine read nothing anew.
    (nnmatrix-store-mark store "matrix" 1000006 1000006 nil)
    (nnmatrix-store-add-older store "!a" 1 (list (nnmatrix-test-message 0 :sender "@me:x" :ts 1)) nil)
    (should (equal (nnmatrix-store-unread store "matrix") '(1000006)))))

(ert-deftest nnmatrix-store-push-rules ()
  "They are kept from the account data, and a change changes every group."
  (let* ((dir (make-temp-file "nnmatrix-test" t)) (file (expand-file-name "s.sqlite" dir))
         (rules '((room . [((rule_id . "!a") (enabled . t) (default . :false) (actions . []))])))
         (event `[((type . "m.push_rules") (content (global ,@rules)))]))
    (unwind-protect
        (let ((store (nnmatrix-store-open file "@me:x")))
          (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
          (nnmatrix-store-take-changed store)
          (should-not (nnmatrix-store-push-rules store))
          (nnmatrix-test-sync store nil :account-data event)
          (should (equal (nnmatrix-store-push-rules store) rules))
          (should (equal (nnmatrix-store-take-changed store) '("matrix")))
          (nnmatrix-test-sync store nil :account-data event)
          (should-not (nnmatrix-store-take-changed store))
          (should-not (nnmatrix-store-set-push-rules store '((nothing . t))))
          (nnmatrix-store-close store)
          (setq store (nnmatrix-store-open file "@me:x"))
          (should (equal (nnmatrix-store-push-rules store) rules))
          (nnmatrix-store-close store))
      (delete-directory dir t))))

(ert-deftest nnmatrix-store-groups-by-network-and-rule ()
  (nnmatrix-test-with-store store
    (let ((bridge (lambda (protocol name)
                    `((type . "m.bridge") (state_key . "k") (sender . "@bot:x") (origin_server_ts . 1)
                      (event_id . ,(concat "$bridge-" protocol))
                      (content (protocol (id . ,protocol) (displayname . ,name)))))))
      (nnmatrix-test-sync store (nnmatrix-test-room "!s1" :name "General" :state (list (funcall bridge "slackgo" "Slack"))
                                                    :timeline (nnmatrix-test-messages 1 2)))
      (nnmatrix-test-sync store (nnmatrix-test-room "!s2" :name "Général" :state (list (funcall bridge "slackgo" "Slack"))
                                                    :timeline (nnmatrix-test-messages 11 12)))
      (nnmatrix-test-sync store (nnmatrix-test-room "!z" :name "王" :state (list (funcall bridge "zulipgo" "Zulip Chat"))
                                                    :timeline (nnmatrix-test-messages 21 21)))
      (should (equal (mapcar #'car (nnmatrix-store-groups store)) '("slack" "zulip-chat")))
      (nnmatrix-store-mark store "slack" 1000003 1000003 nil)
      ;; Rooms of their own, in order of arrival, named apart and ASCII.
      (let ((nnmatrix-group-rules `(("\\`G.n" . t)
                                    (,(lambda (room) (equal (plist-get room :network) "zulip-chat")) . t))))
        (nnmatrix-store-regroup store)
        (pcase-let ((`(,a ,b ,z) (mapcar #'car (nnmatrix-store-groups store))))
          (should (equal (list a b) '("slack.general" "slack.general-2")))
          (should (string-match-p "\\`zulip-chat\\.room-[0-9a-f]+\\'" z)))
        ;; Read state goes along.
        (should (equal (nnmatrix-store-unread store "slack.general-2") '(1000001)))
        ;; A new name moves nothing.
        (nnmatrix-test-sync store (nnmatrix-test-room "!s1" :name "Genuine" :timeline (nnmatrix-test-messages 3 3)))
        (should (equal (car (nnmatrix-store-number store "$3")) "slack.general")))
      ;; And back.  Numbers are not used twice.
      (nnmatrix-store-regroup store)
      (should (equal (mapcar #'car (nnmatrix-store-groups store)) '("slack" "zulip-chat")))
      (should (> (cdr (nnmatrix-store-number store "$1")) 1000004)))))

(ert-deftest nnmatrix-store-search-finds-chinese-words ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (list (nnmatrix-test-message 1 :body "今天晚上吃飯嗎")
                                                                       (nnmatrix-test-message 2 :body "Café au lait"))))
    (should (equal (mapcar #'cadr (nnmatrix-store-search store "\"晚 上\"")) '(1000001)))
    (should-not (nnmatrix-store-search store "\"上 晚\""))
    (should (equal (mapcar #'cadr (nnmatrix-store-search store "cafe")) '(1000002)))))

(ert-deftest nnmatrix-store-invites-and-leaving ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (list :id "!i" :membership 'invite))
    (should-not (nnmatrix-store-room store "!i"))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)))
    (nnmatrix-test-sync store (list :id "!a" :membership 'leave))
    ;; What was said stays.
    (should-not (plist-get (nnmatrix-store-room store "!a") :joined))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1")))))

(ert-deftest nnmatrix-store-failure-changes-nothing ()
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 1)) :pos "1")
    (should-error
     (cl-letf (((symbol-function 'nnmatrix-store--apply-receipts) (lambda (&rest _) (error "No"))))
       (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 2 2))
                           :receipts (nnmatrix-test-receipt "!a" "$2") :pos "2")))
    ;; The position too, so that the same is sent again.
    (should (equal (nnmatrix-store-meta store "pos") "1"))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1")))
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 2 2)))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2")))))

(ert-deftest nnmatrix-store-reopens ()
  (let* ((dir (make-temp-file "nnmatrix-test" t)) (file (expand-file-name "a/s.sqlite" dir)))
    (unwind-protect
        (let ((store (nnmatrix-store-open file "@me:x")) epoch)
          (nnmatrix-test-sync store (nnmatrix-test-room "!a" :timeline (nnmatrix-test-messages 1 2)))
          (setq epoch (nnmatrix-store-epoch store))
          (nnmatrix-store-close store)
          (should-not (nnmatrix-store-live-p store))
          (should (= #o600 (file-modes file)))
          (setq store (nnmatrix-store-open file "@me:x"))
          (should (equal epoch (nnmatrix-store-epoch store)))
          (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2")))
          (nnmatrix-store-close store)
          (should-error (nnmatrix-store-open file "@other:x")))
      (delete-directory dir t))))

(defun nnmatrix-store-tests--bridge (channel)
  "Return the state of a room bridged to Google Voice's CHANNEL."
  `((type . "m.bridge") (state_key . "k") (sender . "@bot:x") (origin_server_ts . 1) (event_id . "$b")
    (content (protocol (id . "gvoice")) (channel (id . ,channel)))))

(ert-deftest nnmatrix-store-upgrades ()
  "A store of the first version keeps what it has, and is told of the rooms again."
  (let* ((dir (make-temp-file "nnmatrix-test" t)) (file (expand-file-name "s.sqlite" dir)))
    (unwind-protect
        (let ((nnmatrix-store--version 1)
              (nnmatrix-store--schema
               (mapcar (lambda (statement) (string-replace " channel TEXT," "" statement))
                       nnmatrix-store--schema))
              store)
          (setq store (nnmatrix-store-open file "@me:x"))
          (should-error (nnmatrix-store--select store "SELECT channel FROM room"))
          (nnmatrix-store--execute store "INSERT INTO room (id, name, protocol) VALUES ('!a', 'Al', 'gvoice')")
          (nnmatrix-store-set-meta store "pos" "sss:7")
          (nnmatrix-store-close store)
          (setq nnmatrix-store--version 2)
          (setq store (nnmatrix-store-open file "@me:x"))
          (should-not (nnmatrix-store-meta store "pos"))
          (should (equal "Al" (plist-get (nnmatrix-store-room store "!a") :name)))
          (nnmatrix-test-sync store (nnmatrix-test-room "!a" :initial t :state (list (nnmatrix-store-tests--bridge "c.1"))))
          (should (equal "c.1" (plist-get (nnmatrix-store-room store "!a") :channel)))
          (nnmatrix-store-set-meta store "pos" "sss:8")
          (nnmatrix-store-close store)
          ;; Once.
          (setq store (nnmatrix-store-open file "@me:x"))
          (should (equal "sss:8" (nnmatrix-store-meta store "pos")))
          (nnmatrix-store-close store)
          (setq nnmatrix-store--version 1)
          (should-error (nnmatrix-store-open file "@me:x")))
      (delete-directory dir t))))

(ert-deftest nnmatrix-store-told-again ()
  "After a sync without a position nothing is there twice, or unread again."
  (nnmatrix-test-with-store store
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :count 1 :timeline (nnmatrix-test-messages 1 3)))
    (nnmatrix-store-mark store "matrix" 1000003 1000003 t)
    (nnmatrix-test-sync store (nnmatrix-test-room "!a" :initial t :limited t :count 1
                                                  :timeline (nnmatrix-test-messages 2 4)))
    (should (equal (nnmatrix-test-texts store "matrix") '("m1" "m2" "m3" "m4")))
    (should (equal (nnmatrix-store-unread store "matrix") '(1000004)))))

(ert-deftest nnmatrix-store-rooms-by-last-message ()
  "All rooms, those with the latest messages first, the silent ones last by name."
  (nnmatrix-test-with-store store
    (dolist (room (list (nnmatrix-test-room "!z" :name "zeta")
                        (nnmatrix-test-room "!a" :name "Old" :timeline (nnmatrix-test-messages 1 2))
                        (nnmatrix-test-room "!b" :name "New" :timeline (nnmatrix-test-messages 5 6))
                        (nnmatrix-test-room "!y" :name "Alpha")))
      (nnmatrix-test-sync store room))
    (should (equal (mapcar (lambda (room) (cons (plist-get room :name) (plist-get room :latest)))
                           (nnmatrix-store-rooms store))
                   '(("New" . 6000) ("Old" . 2000) ("Alpha") ("zeta"))))
    (should (equal (mapcar #'nnmatrix-message-text (nnmatrix-store-latest-messages store "!b" 1)) '("m6")))
    (should (equal (mapcar #'nnmatrix-message-text (nnmatrix-store-latest-messages store "!b" 9)) '("m5" "m6")))
    (should-not (nnmatrix-store-latest-messages store "!y" 9))))

(provide 'nnmatrix-store-tests)

;;; nnmatrix-store-tests.el ends here
