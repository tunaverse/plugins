#!tuna
(import (test) (test-runner) (test-user) (buffers) (chat) (chat conversation) (acp client) (acp) (acp-test) (chat-test) (acp-test chat))

(test "the chat open at quit opens again on its session, its conversation drawn and its unsent prompt kept"
  (test-runner:wait-until (lambda () (pair? (acp/client:sessions))))
  (let ([s (car (acp/client:sessions))])
    (acp-test:idle s)
    (test-user:settle)
    (check-equal? (string-append "*fake: " (path-last (getenv "HOME")) "*") (buffers:name (chat/conversation:buffer s)))
    (check-equal? "unsent words" (chat-test:prompt-text s))
    (chat/conversation:show! s)
    (test-user:settle)
    (check-equal? '("Kept") (acp-test/chat:texts "chat-reply"))))
