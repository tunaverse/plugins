#!tuna
(import (tuna) (test-runner) (pi client) (test-pi) (pi-test) (pi-test reopening) (processes-test holding))

(define chat (pi-test:started (getenv "HOME") "kept-session"))

(define (saved-dialogs) (map (lambda (e) (length (vector-ref e 4))) (pi-test/reopening:saved-chats)))

(test-pi:say! (pi-test:fake chat) (test-pi:ui-request "q1" "confirm" '("title" . "Sure?")))
(test-runner:wait-until (lambda () (equal? '(1) (saved-dialogs))))
(pi/client:answer! chat (car (pi/client:chat-dialogs chat)) #t)
(test-runner:wait-until (lambda () (equal? '(0) (saved-dialogs))))
(processes-test/holding:kill-self!)
