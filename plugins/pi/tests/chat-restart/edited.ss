#!tuna
(import (test) (test-user) (test-runner) (pi client) (chat) (chat conversation) (pi) (test-pi) (pi-test chat) (pi-test edits))

(pi-test/edits:save!)

(define (sent f) (map (lambda (r) (pi-test/chat:ref r "message")) (filter (lambda (r) (equal? "prompt" (pi-test/chat:ref r "type"))) (test-pi:requests f))))

(test "the edit is in the prompt, the chat ends before the message, and RET sends it from there"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (pi-test/chat:idle chat)
    (chat/conversation:show! chat)
    (test-runner:wait-until (lambda () (equal? '("First") (pi-test/chat:texts "chat-user-message"))) (lambda () (pi-test/chat:texts "chat-user-message")))
    (check-equal? '("And then more" ("Editing what you said Back")) (list (pi-test/chat:prompt-text chat) (pi-test/chat:texts "chat-place")))
    (test-user:press! "RET")
    (test-runner:wait-until (lambda () (equal? "a draft" (pi-test/chat:prompt-text chat))))
    (let ([sent (sent (pi-test/chat:fake chat))])
      (check-equal? 2 (length sent))
      (check-equal? "And then more" (cadr sent)))))
