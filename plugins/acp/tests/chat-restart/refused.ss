#!tuna
(import (tuna) (test) (test-runner) (test-user) (views) (chat) (chat conversation) (acp client) (acp) (acp-test) (acp-test chat))

(define left (call-with-input-file "left" read))

(test "a chat whose agent refuses its session comes back to its window all the same, and says so"
  (test-runner:wait-until (lambda () (= 2 (length (acp/client:sessions)))))
  (let* ([window (cadr left)]
         [s (find (lambda (s) (equal? (cdr window) (acp/client:session-id s))) (acp/client:sessions))])
    (test-runner:wait-until (lambda () (eq? 'exited (acp/client:session-activity s))))
    (test-user:settle)
    (check (eq? (views:buffer (views:find (car window))) (chat/conversation:buffer s)))
    (check-equal? '("Fake refused the session: no such session" "Restart Fake") (acp-test/chat:texts "chat-notice"))))
