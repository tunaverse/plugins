#!tuna
(import (tuna) (test) (test-user) (test-runner) (hooks) (views) (layout) (chat) (chat conversation) (pi client) (pi) (test-pi) (pi-test chat))

(define (end f) (test-pi:exit! f 1 "no such extension"))

(hooks:add! test-pi:fake-started end)

(test "a Pi that does not start leaves its chat's window a chat that says so, the draft in it"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))] [v (layout:selected-view)])
    (test-runner:wait-until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
    (test-user:settle)
    (check (eq? (views:buffer v) (chat/conversation:buffer chat)))
    (check-equal? '("Pi exited with status 1.no such extension" "Restart Pi") (pi-test/chat:texts "chat-notice"))
    (check-equal? "unsent words" (pi-test/chat:prompt-text chat))))
