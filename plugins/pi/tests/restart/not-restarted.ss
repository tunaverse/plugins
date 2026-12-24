#!tuna
(import (tuna) (test) (test-runner) (commands) (processes) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "after a Tuna that ended before a restart's new Pi answered, the chat has its old Pi and no other Pi is held"
  (let ([chat (pi-test/reopening:chat-on "kept-session")])
    (test-runner:wait-until (lambda () (pi/client:chat-process chat)))
    (check-equal? (car (pi-test/reopening:started-pids (getenv "HOME"))) (pi-test/reopening:pid-of chat))
    (pi-test:idle chat)
    (commands:run processes:stop-unclaimed)))
