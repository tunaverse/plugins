#!tuna
(plugin (completion-test bad-source title-twice))
(import (completion))

(define source (completion:source (candidates (vector)) (title "a") (title "b")))
