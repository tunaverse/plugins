#!tuna
(import (tuna) (test) (test-runner) (commands) (processes) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "after a Tuna killed before a restart's new Pi answered, the chat has its old Pi, and the new one is reported and ended by stop-unclaimed"
  (let ([pids (pi-test/reopening:started-pids (getenv "HOME"))])
    (check-equal? 2 (length pids))
    (test-runner:wait-until (lambda () (getprop 'pi-test 'reported #f)))
    (check-equal? (car pids) (pi-test/reopening:pid-of (car (pi/client:chats))))
    (check (processes-test/holding:running? (cadr pids)))
    (commands:run processes:stop-unclaimed)
    (check (processes-test/holding:ended-within? (cdr pids) 3))
    (check (processes-test/holding:running? (car pids)))))
