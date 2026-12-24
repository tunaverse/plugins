#!tuna
(import (tuna) (test) (test-runner) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "a restart asked for by any module, as by a key, takes back a Pi still held on the session once the chat's own has ended"
  (let ([chat (pi-test/reopening:chat-on "kept-session")] [pids (pi-test/reopening:started-pids (getenv "HOME"))])
    (test-runner:wait-until (lambda () (getprop 'pi-test 'reported #f)))
    (check-equal? (car pids) (pi-test/reopening:pid-of chat))
    (processes-test/holding:kill! (car pids) 9)
    (test-runner:wait-until (lambda () (eq? 'exited (pi/client:chat-activity chat))))
    (pi/client:restart! chat)
    (check-equal? (cadr pids) (pi-test/reopening:pid-of chat))
    (pi-test:idle chat)
    (check-equal? pids (pi-test/reopening:started-pids (getenv "HOME")))))
