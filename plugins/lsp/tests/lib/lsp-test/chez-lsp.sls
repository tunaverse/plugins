#!tuna
(plugin (lsp-test chez-lsp))
(import (lsp))

(lsp:define-server chez-lsp '("chez-lsp" "--stdio"))
