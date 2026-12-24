#!tuna
(import (tuna) (test) (test-runner) (processes) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "the chat has the Pi whose holder was starting, not another"
  (let ([chat (pi-test/reopening:chat-on "kept-session")])
    (test-runner:wait-until (lambda () (pi/client:chat-process chat)))
    (check-equal? (processes-test/holding:kept "held-id") (processes:id (pi/client:chat-process chat)))
    (pi-test:idle chat)))
