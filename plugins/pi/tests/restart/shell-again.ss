#!tuna
(import (tuna) (test) (test-runner) (pi client) (test-pi) (pi-test) (pi-test reopening))

(define (shells chat)
  (map (lambda (i) (list (pi/client:shell-command-line i) (pi/client:shell-command-state i) (pi/client:shell-command-output i)))
       (filter pi/client:shell-command? (pi/client:chat-transcript chat))))

(test "a command that ran is shown again and can be stopped, and what waits in Pi's queue is what was sent"
  (let ([chat (pi-test/reopening:chat-on "kept-session")])
    (test-runner:wait-until (lambda () (pair? (shells chat))) (lambda () (pi-test:transcript chat)))
    (check (pi/client:chat-working? chat))
    (let ([f (pi-test:fake chat)])
      (test-pi:say! f (test-pi:event "bash_execution_update" '("delta" . "more")))
      (test-runner:wait-until (lambda () (equal? '(("make test" running "more")) (shells chat))) (lambda () (shells chat)))
      (check-equal? '(("look at this" ("look at this" . picture))) (let-values ([(steering follow-ups) (pi/client:chat-queue chat)]) steering))
      (pi/client:stop-shell! chat)
      (test-runner:wait-until (lambda () (test-pi:last-request f "abort_bash")))
      (test-pi:say! f '(("type" . "response") ("id" . "from-before") ("command" . "bash") ("success" . #t)
                        ("data" . (("output" . "all of it") ("exitCode" . null) ("cancelled" . #t) ("truncated" . #f)))))
      (test-runner:wait-until (lambda () (equal? '(("make test" stopped "all of it")) (shells chat))) (lambda () (shells chat)))
      (check (not (pi/client:chat-working? chat))))
    (pi/client:stop! chat)))
