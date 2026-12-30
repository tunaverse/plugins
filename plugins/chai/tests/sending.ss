#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chat) (chat-test))

(chai-test:serve!)

(define s (chai-test:started))

(test "a message is answered, the reply drawn, and the chat idle again"
  (chai-test:ask-and-wait! s "hello there")
  (check-equal? '("hello there") (chai-test:texts "chat-user-message"))
  (check (chai-test:contains? (chai-test:shown s) "You said: hello there"))
  (check-equal? "" (chai-test:prompt)))

(test "the status names the model, that it is idle, and what it cost"
  (check (chai-test:contains? (chat:show-status (chat-test:view)) "stand-in · idle")))

(test "a reply shows as it comes, and a message sent meanwhile waits and is read next"
  (chai-test:say! (chai-test:script "one two three four" (list (chai-test:tool "bash" "command" "sleep 2"))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "sleep 2")))
  (chai-test:say! "steer me")
  (chai-test:waiting-for (lambda () (equal? '("Steer steer me") (chai-test:texts "chat-queued")))
    (lambda () (chai-test:texts "chat-queued")))
  (chai-test:done s)
  (chai-test:waiting-for (lambda () (null? (chai-test:texts "chat-queued"))))
  (check (chai-test:contains? (chai-test:shown s) "steer me")))

(test "M-RET sends as RET does, since Chai has no turn-end delivery"
  (test-user:type! "follow")
  (test-user:press! "M-RET")
  (chai-test:done s)
  (check (chai-test:contains? (chai-test:shown s) "You said: follow")))

(test "C-c C-k stops the turn, and the call says that it was stopped"
  (chai-test:say! (chai-test:script "never" (list (chai-test:tool "bash" "command" "sleep 30"))))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "running")))
  (test-user:press! "C-c C-k")
  (chai-test:done s)
  (check (chai-test:contains? (chai-test:shown s) "stopped")))

(test "Chai is given the folder without a slash at its end"
  (let ([folder (cdr (assoc "folder" (cdr (assoc "about" (chai-test:listed (chai/client:session-id s))))))])
    (check-equal? (chai-test:work) folder)))
