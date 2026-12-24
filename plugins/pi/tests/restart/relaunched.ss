#!tuna
(import (test) (test-runner) (processes) (pi client) (test-pi) (pi-test))

(test "a saved chat whose Pi's holder is gone is started again on its session, with the configured command"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (pi-test:idle chat)
    (check-equal? '(1 "kept-session") (list (length (pi/client:chats)) (pi/client:chat-session-id chat)))
    (check-equal? '() (pi/client:chat-dialogs chat))
    (check-equal? '("--from-init" "--mode" "rpc" "--session-id" "kept-session" "--extension") (list-head (test-pi:arguments (pi-test:fake chat)) 6))
    (pi/client:stop! chat)))
