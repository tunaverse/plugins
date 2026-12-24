#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-user) (test-runner) (buffers) (views) (layout) (options) (tables) (hooks)
        (mail) (mail store) (mail sync) (mail list) (mail folders) (mail-test maildir) (mail-test screens) (mail-test panel))

(mail-test/maildir:require-programs! '("notmuch"))
(mail-test/maildir:sample!)
(options:set! mail/sync:command #f)

(define accounts (tables:entries mail/store:accounts))

(define notes (buffers:make "notes" "some notes\n"))
(define main (layout:selected-view))

(views:set-buffer! main notes)

(test "with no account the lists stand without counts, and the inbox's says why it cannot be shown"
  (for-each (lambda (entry) (tables:remove! mail/store:accounts (car entry))) accounts)
  (mail:show-folders)
  (mail-test/screens:wait-until (lambda () (pair? (mail-test/panel:rows))))
  (check-equal? '("inbox") (car (mail-test/panel:shown)))
  (check-equal? (list main notes) (list (layout:selected-view) (views:buffer main)))
  (mail-test/panel:go-to-row! "inbox")
  (check (mail-test/maildir:contains? (mail-test/screens:refused-by "RET") "No mail account"))
  (mail-test/maildir:use-accounts!))

(test "with no sidebar the panel has a view of its own, and a list opens beside it, where no mail was shown before too"
  (test-user:press! "g")
  (mail-test/screens:wait-until (lambda () (member '("inbox" "4") (mail-test/panel:shown))))
  (mail-test/screens:press-until-shown! "RET" "*mail: inbox*")
  (check-equal? (list main #t) (list (layout:selected-view) (mail-test/panel:open?))))

(test "a list opened from the panel alone on the screen gets a view of its own"
  (let ([panel (mail-test/panel:view)])
    (layout:select! panel)
    (layout:delete-part! (layout:view-node main))
    (test-user:settle)
    (mail-test/panel:go-to-row! "sent")
    (mail-test/screens:press-until-shown! "RET" "*mail: sent*")
    (check-equal? (list 2 (mail/folders:buffer)) (list (length (filter (lambda (v) (not (layout:locked? (layout:view-node v)))) (layout:views))) (views:buffer panel)))
    (layout:select! panel)
    (test-user:settle)))

(test "turning to mail with the panel to show ends with the list and the panel side by side, once"
  (let ([entries 0] [view (layout:find-view (buffers:find "*mail: sent*"))])
    (hooks:add! mail:entered mail:show-folders)
    (hooks:add! mail:entered (lambda () (set! entries (+ entries 1))))
    (layout:delete-part! (layout:view-node (mail-test/panel:view)))
    (layout:select! view)
    (layout:switch-to-buffer notes)
    (test-user:settle)
    (test-user:press! "M-x")
    (test-user:type! "mail")
    (mail-test/screens:press-until-shown! "RET" "*mail: inbox*")
    (check-equal? (list 1 view #t) (list entries (layout:selected-view) (mail-test/panel:open?)))))
