;;; nnmatrix-push-tests.el --- Tests for nnmatrix-push  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ben H. W.
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'nnmatrix-push)
(require 'nnmatrix-test-lib)

(defun nnmatrix-push-tests--rule (id actions &rest more)
  "Return an enabled push rule ID with ACTIONS and MORE of it."
  ;; MORE first, so that what it says comes before what is said here.
  `(,@more (rule_id . ,id) (enabled . t) (default . :false) (actions . ,(vconcat actions))))

(defun nnmatrix-push-tests--match (key pattern)
  "Return a condition that KEY matches PATTERN."
  `((kind . "event_match") (key . ,key) (pattern . ,pattern)))

(defconst nnmatrix-push-tests--notify '("notify" ((set_tweak . "highlight"))))

(defun nnmatrix-push-tests--rules ()
  "Return the rules of @me:x: as a homeserver's by default, with a keyword.
!q:x is set to mentions and keywords, !m:x muted, !l:x to all messages."
  `((override
     . [,(nnmatrix-push-tests--rule ".m.rule.master" nil '(enabled . :false) '(conditions . []))
        ,(nnmatrix-push-tests--rule "!m:x" nil `(conditions . [,(nnmatrix-push-tests--match "room_id" "!m:x")]))
        ,(nnmatrix-push-tests--rule ".m.rule.suppress_notices" '("dont_notify")
                                    `(conditions . [,(nnmatrix-push-tests--match "content.msgtype" "m.notice")]))
        ,(nnmatrix-push-tests--rule ".m.rule.is_user_mention" nnmatrix-push-tests--notify
                                    '(conditions . [((kind . "event_property_contains")
                                                     (key . "content.m\\.mentions.user_ids")
                                                     (value . "@me:x"))]))
        ,(nnmatrix-push-tests--rule ".m.rule.contains_display_name" nnmatrix-push-tests--notify
                                    '(conditions . [((kind . "contains_display_name"))]))
        ,(nnmatrix-push-tests--rule ".m.rule.is_room_mention" nnmatrix-push-tests--notify
                                    '(conditions . [((kind . "event_property_is")
                                                     (key . "content.m\\.mentions.room") (value . t))
                                                    ((kind . "sender_notification_permission")
                                                     (key . "room"))]))])
    (content
     . [,(nnmatrix-push-tests--rule ".m.rule.contains_user_name" nnmatrix-push-tests--notify
                                    '(pattern . "me"))
        ,(nnmatrix-push-tests--rule "dinner" '("notify") '(pattern . "din*er"))
        ,(nnmatrix-push-tests--rule "off" '("notify") '(pattern . "never") '(enabled . :false))])
    (room . [,(nnmatrix-push-tests--rule "!q:x" nil)
             ,(nnmatrix-push-tests--rule "!l:x" '("notify" ((set_tweak . "sound") (value . "default"))))])
    (underride
     . [,(nnmatrix-push-tests--rule ".m.rule.room_one_to_one" '("notify")
                                    `(conditions . [((kind . "room_member_count") (is . "2"))
                                                    ,(nnmatrix-push-tests--match "type" "m.room.message")]))
        ,(nnmatrix-push-tests--rule ".m.rule.message" nil
                                    `(conditions . [,(nnmatrix-push-tests--match "type" "m.room.message")]))])))

(defmacro nnmatrix-push-tests--with-rooms (store &rest body)
  "Evaluate BODY with STORE having the rules and a message in each room.
The messages are numbered by room: 1 in !q:x, where @me:x is called
Ben, 2 in !m:x, 3 in !l:x, 4 in !d:x."
  (declare (indent 1) (debug t))
  `(nnmatrix-test-with-store ,store
     (nnmatrix-store-set-push-rules ,store `((global ,@(nnmatrix-push-tests--rules))))
     (cl-loop for room in '("!q:x" "!m:x" "!l:x" "!d:x") for n from 1
              do (nnmatrix-test-sync ,store (nnmatrix-test-room
                                             room :state (list (nnmatrix-test-member "@me:x" "Ben")
                                                               (nnmatrix-test-member "@al:x" "Al")
                                                               (nnmatrix-test-member "@bo:x" "Bo"))
                                             :timeline (list (nnmatrix-test-message n)))))
     ,@body))

(defun nnmatrix-push-tests--notifies-p (store room &rest message)
  "Whether a MESSAGE, `nnmatrix-test-message's arguments, in ROOM of STORE notifies."
  (let ((event (apply #'nnmatrix-test-message 99 message)))
    ;; What MESSAGE says of the content comes after what it has by default.
    (setf (alist-get 'content event) (reverse (alist-get 'content event)))
    (nnmatrix-push--notify-p
     (nnmatrix-push-actions (nnmatrix-store-push-rules store)
                            `((room_id . ,room) ,@event)
                            (list :display-name (nnmatrix-store-member-name store room "@me:x")
                                  :members (lambda () (length (nnmatrix-store-members store room))))))))

(ert-deftest nnmatrix-push-room-levels ()
  "As Element tells them."
  (nnmatrix-push-tests--with-rooms store
    (should (equal (mapcar (lambda (room) (nnmatrix-push-room-notifications store room))
                           '("!q:x" "!m:x" "!l:x" "!d:x"))
                   '(mentions mute all default)))
    ;; A disabled rule is none; one that says dont_notify, as older ones did, silences.
    (let ((rules (nnmatrix-push-tests--rules)))
      (setf (alist-get 'room rules) (vector (nnmatrix-push-tests--rule "!q:x" nil '(enabled . :false))
                                            (nnmatrix-push-tests--rule "!l:x" '("dont_notify"))))
      (should (eq (nnmatrix-push-room-level rules "!q:x") 'default))
      (should (eq (nnmatrix-push-room-level rules "!l:x") 'mentions)))
    (should (eq (nnmatrix-push-room-level nil "!q:x") 'default))))

(ert-deftest nnmatrix-push-rules-applied ()
  (nnmatrix-push-tests--with-rooms store
    (cl-flet ((notifies (&rest message) (apply #'nnmatrix-push-tests--notifies-p store "!q:x" message)))
      ;; Mentions and keywords notify, and nothing else does.
      (should-not (notifies))
      (should (notifies :content '((m.mentions (user_ids . ["@me:x"])))))
      (should-not (notifies :content '((m.mentions (user_ids . ["@al:x"])))))
      (should (notifies :content '((m.mentions (room . t)))))
      (should (notifies :body "Dinner, at 7?"))
      (should (notifies :body "dinner"))
      (should-not (notifies :body "dinnertime"))
      (should-not (notifies :body "never"))
      ;; The name and the user name count where the message does not say whom
      ;; it mentions.
      (should (notifies :body "ask ben."))
      (should-not (notifies :body "ask benny"))
      (should (notifies :body "ME too"))
      (should-not (notifies :body "ask ben" :content '((m.mentions)))))
    ;; Bots are not heard; nor is anybody in a muted room.
    (should-not (nnmatrix-push-tests--notifies-p store "!l:x" :content '((msgtype . "m.notice"))))
    (should (nnmatrix-push-tests--notifies-p store "!l:x"))
    (should-not (nnmatrix-push-tests--notifies-p store "!m:x" :content '((m.mentions (user_ids . ["@me:x"])))))
    ;; By default, the rules of underride: here, direct chats of two only.
    (should-not (nnmatrix-push-tests--notifies-p store "!d:x"))
    (nnmatrix-store--execute store "DELETE FROM member WHERE room = '!d:x' AND user = '@bo:x'")
    (should (nnmatrix-push-tests--notifies-p store "!d:x"))))

(ert-deftest nnmatrix-push-quiet-messages ()
  "Those of rooms set to mentions and keywords, or muted, that do not notify."
  (nnmatrix-push-tests--with-rooms store
    (cl-flet ((quiet (room) (nnmatrix-push-quiet-p
                             store (car (nnmatrix-store-latest-messages store room 1)))))
      (should (equal (mapcar #'quiet '("!q:x" "!m:x" "!l:x" "!d:x")) '(t t nil nil)))
      (nnmatrix-test-sync store (nnmatrix-test-room
                                 "!q:x" :timeline (list (nnmatrix-test-message 5 :body "Ben?"))))
      (should-not (quiet "!q:x"))
      (should (nnmatrix-push-message-notifies-p
               store (car (nnmatrix-store-latest-messages store "!q:x" 1)))))))

(ert-deftest nnmatrix-push-paths-and-globs ()
  (should (equal (nnmatrix-push--path "content.m\\.mentions.user_ids") '(content m.mentions user_ids)))
  (should (equal (nnmatrix-push--path "a\\\\.b") '(a\\ b)))
  (should (eq (nnmatrix-push--value '((content (body . "x"))) "content.msgtype") 'absent))
  (should (eq (nnmatrix-push--value '((content (url . :null))) "content.url") :null))
  (should (nnmatrix-push--matches-p (nnmatrix-push--glob "a?c*") "ABCdef\nghi" nil))
  (should-not (nnmatrix-push--matches-p (nnmatrix-push--glob "a.c") "abc" nil))
  (should-not (nnmatrix-push--matches-p (nnmatrix-push--glob "abc") "xabc" nil)))

(defun nnmatrix-push-tests--set (store from to)
  "Set !q:x of STORE, as FROM, to TO; return the requests made, in order.
The homeserver answers a request for the rules with those of FROM."
  (let ((requests nil)
        (rules (nnmatrix-push-tests--rules))
        (session (make-nnmatrix-session :user-id "@me:x" :store store))
        (nnmatrix-sync-functions nil))
    (setf (alist-get 'room rules)
          (seq-remove (lambda (rule) (equal (alist-get 'rule_id rule) "!q:x")) (alist-get 'room rules))
          (alist-get 'override rules) (append (alist-get 'override rules) nil))
    (pcase from
      ('mentions (push (nnmatrix-push-tests--rule "!q:x" nil) (alist-get 'room rules)))
      ('mute (push (nnmatrix-push-tests--rule "other" nil `(conditions . [,(nnmatrix-push-tests--match "room_id" "!q:x")]))
                   (alist-get 'override rules))))
    (setf (alist-get 'room rules) (vconcat (alist-get 'room rules))
          (alist-get 'override rules) (vconcat (alist-get 'override rules)))
    (nnmatrix-store-set-push-rules store `((global ,@rules)))
    (cl-letf (((symbol-function 'nnmatrix-api-wait)
               (lambda (_session endpoint &rest arguments)
                 (push (list (or (plist-get arguments :method) 'get) endpoint (plist-get arguments :data))
                       requests)
                 (if (equal endpoint "pushrules/") `((global ,@rules)) nil))))
      (nnmatrix-push-set-room-notifications session "!q:x" to))
    (nreverse requests)))

(ert-deftest nnmatrix-push-setting-a-room ()
  "As Element does it."
  (nnmatrix-push-tests--with-rooms store
    (should (equal (nnmatrix-push-tests--set store 'default 'mentions)
                   '((put "pushrules/global/room/%21q%3Ax" ((actions . [])))
                     (get "pushrules/" nil))))
    (should (equal (nnmatrix-push-tests--set store 'mentions 'mute)
                   '((delete "pushrules/global/room/%21q%3Ax" nil)
                     (put "pushrules/global/override/%21q%3Ax"
                          ((conditions . [((kind . "event_match") (key . "room_id") (pattern . "!q:x"))])
                           (actions . [])))
                     (get "pushrules/" nil))))
    (should (equal (nnmatrix-push-tests--set store 'mute 'all)
                   '((delete "pushrules/global/override/other" nil)
                     (put "pushrules/global/room/%21q%3Ax"
                          ((actions . ["notify" ((set_tweak . "sound") (value . "default"))])))
                     (get "pushrules/" nil))))
    (should (equal (nnmatrix-push-tests--set store 'mentions 'default)
                   '((delete "pushrules/global/room/%21q%3Ax" nil)
                     (get "pushrules/" nil))))
    (should (equal (nnmatrix-push-tests--set store 'default 'default) '((get "pushrules/" nil))))
    (should-error (nnmatrix-push-tests--set store 'default 'loud))))

(ert-deftest nnmatrix-push-a-rule-already-gone ()
  (nnmatrix-push-tests--with-rooms store
    (let ((session (make-nnmatrix-session :user-id "@me:x" :store store))
          (status 404))
      (cl-letf (((symbol-function 'nnmatrix-api-wait)
                 (lambda (&rest _)
                   (signal 'nnmatrix-error
                           (list "no" (make-plz-error :response (make-plz-response :status status)))))))
        (nnmatrix-push--delete session "room" "!q:x")
        (setq status 500)
        (should-error (nnmatrix-push--delete session "room" "!q:x") :type 'nnmatrix-error)))))

(provide 'nnmatrix-push-tests)

;;; nnmatrix-push-tests.el ends here
