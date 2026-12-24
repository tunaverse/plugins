#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (pi client) (chat) (chat conversation) (pi) (test-pi) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define (end-first f) (test-pi:exit! f 1 "no such extension"))

(hooks:add! test-pi:fake-started end-first)

(define (look chat) (list (pi-test/chat:prompt-text chat) (pi-test/chat:texts "chat-place") (pi-test/chat:texts "chat-user-message")))

(test "the edit is at its place while Pi does not run, nothing is said of the place, and it is there once Pi runs"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (chat/conversation:show! chat)
    (test-runner:wait-until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
    (test-user:settle)
    (check-equal? '("And then more" ("Editing what you said · shown once Pi tells its conversation Back") ()) (look chat))
    (hooks:remove! test-pi:fake-started end-first)
    (pi-test/chat:press! "C-c C-x")
    (test-runner:wait-until (lambda () (equal? '("And then more" ("Editing what you said Back") ("First")) (look chat))) (lambda () (look chat)))
    (test-user:press! "C-c C-b")
    (check-equal? "a draft" (pi-test/chat:prompt-text chat))))
