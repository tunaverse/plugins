#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chat) (chat conversation) (chai) (chat-test))

(chai-test:join!)

(test "a message that Chai refuses when it is sent again is back in the prompt, and the chat says why"
  (test-runner:wait-until (lambda () (pair? (chai/client:chats))))
  (let ([s (car (chai/client:chats))])
    (chat/conversation:show! s)
    (chai-test:waiting-for (lambda () (equal? "written and not answered" (chai-test:prompt))) chai-test:prompt)
    (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "Not sent: ")))
    (chai-test:waiting-for (lambda () (= 1 (length (chai-test:texts "chat-attachment")))))
    (check-equal? '() (chai/client:session-outbox s))
    (check-equal? '() (chai-test:texts "chat-queued"))
    (chai-test:stop-chai!)))
