#!tuna
(import (tuna) (test) (test-runner) (pi) (processes-test holding))

(define (home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "chat-agents-restart/init.ss")
    home))

(define (restarted! home) (call-with-output-file (string-append home "/restarted") (lambda (p) (write #t p))))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "a restart keeps every chat's state, set aside and seen included, and tells only what changed meanwhile"
  (let ([home (home "restarted")])
    (passes "chat-agents-restart/first.ss" home)
    (restarted! home)
    (passes "chat-agents-restart/second.ss" home)))

(test "so does a kill of Tuna"
  (let ([home (home "killed")])
    (let-values ([(status errors) (test-runner:run-file "chat-agents-restart/killed.ss" home)])
      (check-equal? 137 status))
    (restarted! home)
    (passes "chat-agents-restart/second.ss" home)))

(test "a turn is not lost when Pi ends while no Tuna runs, as at a reboot"
  (let ([home (home "rebooted")])
    (let-values ([(status errors) (test-runner:run-file "chat-agents-restart/lost-first.ss" home)])
      (check-equal? 137 status))
    (let ([pids (call-with-input-file (string-append home "/pids") read)])
      (for-each (lambda (pid) (processes-test/holding:kill! pid 9)) pids)
      (check (processes-test/holding:ended-within? pids 5)))
    (restarted! home)
    (passes "chat-agents-restart/lost-second.ss" home)
    (passes "chat-agents-restart/lost-third.ss" home)))
