#!tuna
(import (tuna) (test) (test-runner) (processes) (processes-test holding))
(import (terminal-agents) (terminal-test))

(terminal-test:require-integrated-bash!)

(define (made-home name)
  (let ([home (terminal-test:home-file name)])
    (test-runner:make-home! home "restart/init.ss")
    home))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(define (killed! home)
  (let-values ([(status errors) (test-runner:run-file "restart/killed.ss" home)])
    (check-equal? 137 status)))

(define (let-programs-go-on! home)
  (call-with-output-file (string-append home "/go") (lambda (p) (put-string p "")))
  (test-runner:wait-until
    (lambda () (for-all (lambda (n) (file-exists? (string-append home "/gone-" n))) '("1" "2" "3" "4" "5" "6")))))

(test "agents in terminals outlast a restart of Tuna, and what they did meanwhile is told"
  (let ([home (made-home "restarted")])
    (passes "restart/exits.ss" home)
    (let-programs-go-on! home)
    (passes "restart/restored.ss" home)))

(test "they outlast a SIGKILL of Tuna"
  (let ([home (made-home "killed")])
    (killed! home)
    (let-programs-go-on! home)
    (passes "restart/restored.ss" home)))

(test "where the terminals' holders went too, as at a reboot, the agents say so"
  (let ([home (made-home "lost")])
    (killed! home)
    (let* ([programs (call-with-input-file (string-append home "/pids") read)] [holders (map processes-test/holding:parent programs)])
      (for-each (lambda (holder) (processes-test/holding:kill! holder 9)) holders)
      (check (processes-test/holding:ended-within? (append programs holders) 5)))
    (passes "restart/lost.ss" home)))
