#!tuna
(import (tuna) (test-pi) (pi client))
(advice-add! report (lambda (next c) (next c) (putprop 'pi-test 'reported #t)))
