#!tuna
(plugin (lsp-test bad-forms confirmation))
(import (lsp))

(define confirm (lsp:confirmation sometimes))
