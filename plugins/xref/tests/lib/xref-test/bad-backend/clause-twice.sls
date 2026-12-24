#!tuna
(plugin (xref-test bad-backend clause-twice))
(import (xref))

(define backend (xref:backend "x" [apropos car] [apropos cdr]))
