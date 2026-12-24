#!tuna
(plugin (completion-test bad-source unknown-clause))
(import (completion))

(define source (completion:source (candidates (vector)) (colour "red")))
