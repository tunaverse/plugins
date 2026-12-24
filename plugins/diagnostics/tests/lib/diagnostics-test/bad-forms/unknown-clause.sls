#!tuna
(plugin (diagnostics-test bad-forms unknown-clause))
(import (diagnostics))

(define details (diagnostics:details [colour "red"]))
