#!tuna
(plugin (docs-at-point-test bad-options clause-twice))
(import (docs-at-point))

(define options (docs-at-point:doc-options [thing "a"] [thing "b"]))
