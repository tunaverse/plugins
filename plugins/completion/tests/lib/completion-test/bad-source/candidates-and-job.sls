#!tuna
(plugin (completion-test bad-source candidates-and-job))
(import (completion))

(define worker #f)

(define source (completion:source (candidates (vector)) (job worker #f)))
