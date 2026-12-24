#!tuna
(plugin (completion-test bad-source job-and-stream))
(import (completion))

(define worker #f)

(define source (completion:source (job worker #f) (stream values)))
