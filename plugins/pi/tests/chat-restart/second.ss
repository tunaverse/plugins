#!tuna
(import (test) (test-runner) (pi client) (chat) (pi) (test-pi) (pi-test chat))

(test "the chat on the saved session shows the unsent prompt"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (pi-test/chat:idle chat)
    (check-equal? "kept-session" (pi/client:chat-session-id chat))
    (check-equal? "unsent words" (pi-test/chat:prompt-text chat))))
