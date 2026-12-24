#!tuna
(plugin (treesit-test grammars missing))
(import (languages))

(languages:define-grammar python
  (git "https://github.com/tree-sitter/tree-sitter-python" "0000000000000000000000000000000000000000"))
