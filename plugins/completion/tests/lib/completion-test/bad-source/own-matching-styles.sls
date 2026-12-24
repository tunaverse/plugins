#!tuna
(plugin (completion-test bad-source own-matching-styles))
(import (completion))

(define source (completion:source (stream (lambda (emit) (lambda (input) #f))) (own-matching) (styles '())))
