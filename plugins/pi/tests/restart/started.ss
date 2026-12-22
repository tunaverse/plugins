(import (tuna) (test) (test-runner) (processes) (pi) (pi-test) (pi-test reopening) (processes-test holding))

(test "the chat has the Pi whose holder was starting, not another"
  (let ([chat (pi-test/reopening:chat-on "kept-session")])
    (test-runner:wait-until (lambda () (pi:chat-process chat)))
    (check-equal? (processes-test/holding:kept "held-id") (processes:id (pi:chat-process chat)))
    (pi-test:idle chat)))
