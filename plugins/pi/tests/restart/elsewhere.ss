#!tuna
(import (tuna) (test) (test-runner) (pi client) (pi-test))

(test "a second Tuna of the data folder finds the chat's Pi held by the first: the chat says so and starts no second Pi"
  (test-runner:wait-until (lambda () (pair? (pi/client:chats))))
  (let ([chat (car (pi/client:chats))])
    (test-runner:wait-until (lambda () (eq? (pi/client:chat-activity chat) 'exited)))
    (check-equal? #f (pi/client:chat-process chat))
    (check-equal? '((notice error "Pi may still run on this session where this Tuna cannot take it back, as in another Tuna of this data folder; no second Pi is started here."))
                  (pi-test:transcript chat))
    (check-equal? 1 (length (let ([text (call-with-input-file "pi-fakes/started" get-string-all)])
                              (filter (lambda (c) (char=? c #\newline)) (string->list text)))))))
