#!tuna
(plugin (diagnostics-test bad-forms severity))
(import (diagnostics))

(define severity (diagnostics:severity fatal))
