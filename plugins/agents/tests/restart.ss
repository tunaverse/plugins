#!tuna
(import (tuna) (test) (test-runner) (saved) (agents))

(define (home name) (string-append (getenv "HOME") "/" name))

(define (saved-file home) (string-append home "/.local/share/tuna/saved/" (saved:relative-file '(agents) '%kept)))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(define (kept home) (call-with-input-file (saved-file home) read))

(define (title-of entry) (vector-ref (car entry) 7))

(test "after a restart every state is as it was, set aside and seen included, and nothing is told as new"
  (passes "restart/first.ss" (home "restarted"))
  (passes "restart/second.ss" (home "restarted")))

(test "after a kill of Tuna too"
  (let-values ([(status errors) (test-runner:run-file "restart/killed.ss" (home "killed"))])
    (check (not (eqv? 0 status))))
  (passes "restart/second.ss" (home "killed")))

(test "saved agents with something invalid in one are set aside whole with a warning, and none is there"
  (let* ([home (home "restarted")] [file (saved-file home)] [entries (kept home)] [bad (vector-copy (car (car entries)))])
    (vector-set! bad 14 'maybe)
    (call-with-output-file file (lambda (p) (write (cons (cons bad 0) (cdr entries)) p)) 'replace)
    (passes "restart/rejected.ss" home)
    (check (file-exists? (string-append file ".rejected")))))

(test "an agent its source tells of no more is forgotten after 20 starts"
  (let ([home (home "untold")])
    (passes "restart/untold.ss" home)
    (let* ([entries (kept home)] [entry (car (car entries))])
      (define (after starts)
        (call-with-output-file (saved-file home) (lambda (p) (write (list (cons entry starts)) p)) 'replace)
        (passes "restart/untold.ss" home)
        (map cdr (kept home)))
      (check-equal? '((0 19) (0)) (let* ([kept (after 18)] [forgotten (after 20)]) (list kept forgotten))))))
