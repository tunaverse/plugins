#!tuna
(plugin (lsp-test bad-forms capability))
(import (lsp))

(define ignored (lsp:capabilities hover teleport))
