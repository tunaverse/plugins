#!tuna
(import (tuna) (test) (test-runner) (processes) (calendar-test server) (calendar-test account))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (calendar-test/server:start!))

(define folder (string-append (getenv "HOME") "/killed"))

(define (write! home name value)
  (call-with-output-file (string-append home "/" name) (lambda (port) (write value port)) 'replace))

(define (killed-at n where)
  "Runs a Tuna killed at the Nth request of a sync, and another after it, and returns whether there was an Nth."
  (let ([home (format "~a/~a-~a" folder where n)])
    (test-runner:make-home! home)
    (calendar-test/account:two-calendars! server)
    (for-each (lambda (name title day) (calendar-test/account:put! server "work" name title day))
      '("a.ics" "b.ics" "c.ics") '("Change me" "Delete me" "Elsewhere") '("0310" "0311" "0312"))
    (write! home "port" (calendar-test/server:port server))
    (write! home "at" n)
    (write! home "where" where)
    (let-values ([(status errors) (test-runner:run-file "killed/sending.ss" home)])
      (unless (eqv? status 0) (check-equal? 137 status))
      (let-values ([(after errors) (test-runner:run-file "killed/recovering.ss" home)])
        (check-equal? (list n where "") (list n where errors))
        (check-equal? 0 after))
      (eqv? status 137))))

(define (each where)
  (let loop ([n 1])
    (if (killed-at n where)
        (loop (+ n 1))
        ;; The sync makes more requests than this, so each was reached.
        (check (> n 8)))))

(test "a Tuna killed once each request is answered, before it is kept, loses nothing and sends nothing twice"
  (each 'after))
