;;; nnmatrix-event-tests.el --- Tests for nnmatrix-event  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'mail-parse)
(require 'nnmatrix-event)

(ert-deftest nnmatrix-event-message-ids-go-both-ways ()
  (dolist (id '("$143273582443PhrSn:example.org" "$abc-_DEF123" "$Rqnc/F-dvnEYJTy+q"))
    (let ((message-id (nnmatrix-event-message-id id)))
      (should (string-match-p "\\`<[-A-Za-z0-9_/+=~%]+@matrix\\.invalid>\\'" message-id))
      (should (equal id (nnmatrix-event-from-message-id message-id)))))
  (should-not (nnmatrix-event-from-message-id "<abc@example.org>")))

(ert-deftest nnmatrix-event-addresses-are-valid-and-never-resolve ()
  (should (equal (nnmatrix-event-address "@john.doe:example.org")
                 "john.doe@example.org.matrix.invalid"))
  (should (equal (nnmatrix-event-address "@.x:srv:8448") "%2Ex@srv_8448.matrix.invalid"))
  (should (equal (nnmatrix-event-address "@slackgo_t1-u2:example.org")
                 "slackgo_t1-u2@example.org.matrix.invalid")))

(ert-deftest nnmatrix-event-from-survives-names ()
  (dolist (name '("Alice" "王漢森 (Slack)" "Brien, J." "Zoë" "a\nb"))
    (let ((from (nnmatrix-event-from "@a:b" name)))
      (should-not (string-search "\n" from))
      (should (string-match-p "\\`[ -~]+\\'" from))
      (pcase-let ((`(,address . ,decoded)
                   ;; As Gnus decodes addresses.
                   (mail-header-parse-address (mail-decode-encoded-address-string from))))
        (should (equal address "a@b.matrix.invalid"))
        (should (equal decoded (string-replace "\n" " " name)))))))

(ert-deftest nnmatrix-event-headers-are-one-ascii-line ()
  (let* ((s (concat "這是一個很長的中文句子，" (make-string 60 ?好) " emoji 👍 and English words after it"))
         (encoded (nnmatrix-event-encode-header s)))
    (should (string-match-p "\\`[ -~]+\\'" encoded))
    (should (equal s (mail-decode-encoded-word-string encoded))))
  (should (equal (nnmatrix-event-encode-header "a\tb\n c") "a b c")))

(ert-deftest nnmatrix-event-relations ()
  (let ((edit '((type . "m.room.message")
                (content (body . "* new") (m.new_content (body . "new"))
                         (m.relates_to (rel_type . "m.replace") (event_id . "$1")))))
        (thread '((m.relates_to (rel_type . "m.thread") (event_id . "$root") (is_falling_back . t)
                                (m.in_reply_to (event_id . "$last")))))
        (reply '((m.relates_to (m.in_reply_to (event_id . "$1"))))))
    (should (equal (nnmatrix-event-replaces edit) "$1"))
    (should-not (nnmatrix-event-message-p edit))
    (should (equal (nnmatrix-event-thread thread) "$root"))
    (should-not (nnmatrix-event-parent thread))
    (should (equal (nnmatrix-event-parent reply) "$1"))
    (should (equal (nnmatrix-event-redacts '((type . "m.room.redaction") (content (redacts . "$1")))) "$1"))
    (should (equal (nnmatrix-event-redacts '((type . "m.room.redaction") (redacts . "$2") (content))) "$2"))
    ;; Redacted before we saw it: nothing to read.
    (should-not (nnmatrix-event-message-p '((type . "m.room.message") (content))))))

(ert-deftest nnmatrix-event-texts ()
  (should (equal (nnmatrix-event-text
                  "m.room.message" '((msgtype . "m.text") (body . "> <@a:b> hi\n> there\n\nyes")
                                     (m.relates_to (m.in_reply_to (event_id . "$1")))))
                 "yes"))
  (should (equal (nnmatrix-event-text "m.room.message" '((msgtype . "m.text") (body . "> quoted by hand")))
                 "> quoted by hand"))
  (should (equal (nnmatrix-event-text "m.room.message" '((msgtype . "m.emote") (body . "waves")) "Al")
                 "* Al waves"))
  (should (equal (nnmatrix-event-text "m.room.message" '((msgtype . "m.image") (body . "a.png") (url . "mxc://b/c")))
                 "[image: a.png]"))
  (should (equal (nnmatrix-event-text "m.room.message" '((msgtype . "m.image") (body . "Look!") (filename . "a.png")
                                                         (url . "mxc://b/c")))
                 "Look!"))
  (should (equal (nnmatrix-event-text
                  "org.matrix.msc3381.poll.start"
                  '((org.matrix.msc3381.poll.start
                     (question (org.matrix.msc1767.text . "Tea?"))
                     (answers . [((id . "1") (org.matrix.msc1767.text . "Yes"))
                                 ((id . "2") (org.matrix.msc1767.text . "No"))]))))
                 "Poll: Tea?\n- Yes\n- No")))

(ert-deftest nnmatrix-event-html-is-cleaned ()
  (should (equal (nnmatrix-event-html
                  '((format . "org.matrix.custom.html")
                    (formatted_body . "<mx-reply><blockquote>old</blockquote></mx-reply>hi <img src=\"mxc://a/b\" alt=\":x:\" height=\"32\">")))
                 "hi :x:"))
  (should-not (nnmatrix-event-html '((body . "x")))))

(ert-deftest nnmatrix-event-mentions ()
  (should (nnmatrix-event-mentions-p '((m.mentions (user_ids . ["@me:b"]))) "@me:b"))
  (should (nnmatrix-event-mentions-p '((m.mentions (room . t))) "@me:b"))
  ;; Present but empty: mentions nobody, whatever the text says.
  (should-not (nnmatrix-event-mentions-p '((m.mentions (user_ids . [])) (formatted_body . "matrix.to/#/@me:b")) "@me:b"))
  (should (nnmatrix-event-mentions-p '((formatted_body . "<a href=\"https://matrix.to/#/@me:b\">me</a>")) "@me:b")))

(ert-deftest nnmatrix-event-first-lines ()
  (should (equal (nnmatrix-event-first-line "\n\n hi   there\nx") "hi there"))
  (should (equal (nnmatrix-event-first-line "") ""))
  (should (<= (string-width (nnmatrix-event-first-line (make-string 500 ?x))) 120)))

(ert-deftest nnmatrix-event-json-round-trip ()
  (let ((json "{\"a\":[1,null,false,true,{}],\"b\":{\"c\":\"é\"}}"))
    (should (equal (nnmatrix-json-encode (nnmatrix-json-parse json)) json))))

(provide 'nnmatrix-event-tests)

;;; nnmatrix-event-tests.el ends here
