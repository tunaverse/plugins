#!tuna
(import (tuna) (processes) (processes-test holding) (processes-test restoring))
(putprop 'processes-test 'events '())
(advice-add! report
  (lambda (next c)
    (next c)
    (putprop 'processes-test 'events (cons 'reported (getprop 'processes-test 'events)))))
