#!tuna
(plugin (docs-at-point-test bad-options unknown-clause))
(import (docs-at-point))

(define options (docs-at-point:doc-options [title "total"]))
