#!tuna
(import (tuna) (test) (test-runner) (processes-test holding))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (stardust))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(define (made-home name configuration)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home configuration)
    home))

(define (run-events path)
  (if (file-exists? path)
      (call-with-input-file path (lambda (p) (let loop ([acc '()]) (let ([d (read p)]) (if (eof-object? d) (reverse acc) (loop (cons d acc)))))))
      '()))

(define (server-pid home) (call-with-input-file (string-append home "/server-pid") read))

(test "a server Tuna started outlives a restart of Tuna, and the next Tuna serves the project's buffers from it again"
  (let ([home (made-home "restarted" "restart/init.ss")])
    (passes "restart/first.ss" home)
    (check (processes-test/holding:running? (server-pid home)))
    (passes "restart/second.ss" home)
    (check (processes-test/holding:ended-within? (list (server-pid home)) 3))))

(test "a server whose first line its holder no longer keeps is said to run with its port unknown, and nothing connects"
  (let ([home (made-home "lost" "restart/lost-init.ss")])
    (passes "restart/losing.ss" home)
    (test-runner:wait-until (lambda () (member '(flooded) (run-events (string-append home "/proj/.fake-run")))))
    (passes "restart/lost.ss" home)
    (check (processes-test/holding:ended-within? (list (server-pid home)) 3))))
