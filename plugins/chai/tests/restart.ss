#!tuna
(import (tuna) (test) (test-runner) (chai-test))
;; The files this one runs import it, so a system that does not load it
;; skips this file too.
(import (chai))

(chai-test:serve!)

(define (run-in! home . files)
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (getenv "HOME"))])
        (check-equal? 0 status)
        (check-equal? "" errors)))
    files))

(test "a chat left in the middle of a turn comes back after a restart of Tuna, with nothing missing or doubled"
  (run-in! "" "restart/first.ss" "restart/second.ss"))
