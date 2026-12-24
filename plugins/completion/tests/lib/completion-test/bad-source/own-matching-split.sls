#!tuna
(plugin (completion-test bad-source own-matching-split))
(import (completion))

(define source (completion:source (stream (lambda (emit) (lambda (input) #f))) (own-matching) (split string-length)))
