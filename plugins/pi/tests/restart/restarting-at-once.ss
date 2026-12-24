#!tuna
(import (tuna) (test-runner) (processes) (pi client) (pi-test))

(define chat (pi-test:started (getenv "HOME") "kept-session"))
(define old (pi/client:chat-process chat))
(pi-test:in-task (lambda () (pi/client:restart! chat)))
(test-runner:wait-until
  (lambda () (exists (lambda (p) (and (processes:held? p) (not (eq? p old)))) (processes:all))))
