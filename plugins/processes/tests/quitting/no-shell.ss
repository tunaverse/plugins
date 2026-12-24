#!tuna
(import (tuna) (timers) (processes))

(define (ended-status)
  (define started (processes:start "/usr/bin/true" '() (lambda (bytes end) (void))))
  (let wait ([tries 3000])
    (unless (or (zero? tries) (processes:status started))
      (timers:sleep 0.01)
      (wait (- tries 1))))
  (processes:status started))

(define first-status (ended-status))
(define second-status (ended-status))

(call-with-output-file (string-append (getenv "HOME") "/status")
  (lambda (p) (write (list first-status second-status) p)))
(exit)
