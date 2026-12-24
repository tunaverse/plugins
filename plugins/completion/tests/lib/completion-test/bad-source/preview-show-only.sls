#!tuna
(plugin (completion-test bad-source preview-show-only))
(import (completion))

(define source (completion:source (candidates (vector "a")) (preview values)))
