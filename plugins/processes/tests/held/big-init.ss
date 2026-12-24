#!tuna
(import (processes))
(options:set! processes:log-size (* 20 1024 1024))
(import (processes-test holding) (processes-test restoring))
