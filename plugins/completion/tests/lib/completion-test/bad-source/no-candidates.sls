#!tuna
(plugin (completion-test bad-source no-candidates))
(import (completion))

(define source (completion:source (title "Letters")))
