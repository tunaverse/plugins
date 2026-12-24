#!tuna
(plugin (diagnostics-test bad-forms clause-twice))
(import (diagnostics))

(define details (diagnostics:details [origin "a"] [origin "b"]))
