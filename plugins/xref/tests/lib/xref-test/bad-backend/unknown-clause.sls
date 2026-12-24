#!tuna
(plugin (xref-test bad-backend unknown-clause))
(import (xref))

(define backend (xref:backend "x" [colour 1]))
