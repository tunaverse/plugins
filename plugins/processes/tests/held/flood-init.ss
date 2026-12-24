#!tuna
(import (processes))
(options:set! processes:log-size 65536)
(import (processes-test holding) (processes-test restoring))
