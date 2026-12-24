#!tuna
(import (tuna) (test) (test-runner) (pi client) (pi-test) (pi-test reopening) (processes-test holding))

(test "a chat started on the session of a held Pi that no saved chat names takes that Pi back"
  (check-equal? '() (pi/client:chats))
  (test-runner:wait-until (lambda () (getprop 'pi-test 'reported #f)))
  (let ([chat (pi/client:start (getenv "HOME") "kept-session")] [pid (processes-test/holding:kept "pi-pid")])
    (check-equal? pid (pi-test/reopening:pid-of chat))
    (test-runner:wait-until (lambda () (equal? '("q1" "q2") (map pi/client:dialog-id (pi/client:chat-dialogs chat)))))
    (check-equal? (list pid) (pi-test/reopening:started-pids (getenv "HOME")))))
