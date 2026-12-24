#!tuna
(plugin (lsp-test bad-forms clause))
(import (lsp))

(define server (lsp:server '("x") (colour "red")))
