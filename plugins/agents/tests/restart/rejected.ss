#!tuna
(import (tuna) (test))

(define reported '())

(define (keep next c) (set! reported (cons c reported)))

(advice-add! report keep)

(import (agents))

(advice-remove! report keep)

(test "saved agents that fail their check are reported as a warning, and none is there"
  (check-equal? 1 (length reported))
  (check (warning? (car reported)))
  (check-equal? '() (agents:all)))
