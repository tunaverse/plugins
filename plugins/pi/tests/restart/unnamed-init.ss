(import (tuna) (test-pi) (pi))
(advice-add! report (lambda (next c) (next c) (putprop 'pi-test 'reported #t)))
