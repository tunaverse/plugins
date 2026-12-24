#!tuna
(plugin djot)
(import (languages) (modes) (text) (hooks) (tables))

(tables:define-table keymap "Keys in Djot buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on djot:mode, after text:mode-hook.")

(modes:define-major-mode mode
  (parent text:mode)
  (lighter "Djot")
  (keymap keymap)
  (hook mode-hook))

(languages:define-grammar djot
  (git "https://github.com/jaybonthius/tree-sitter-djot" "3025cd0c9fe0c0b27030725fbec27f8cab98b241"))

(languages:define-language "djot"
  (mode mode)
  (aliases "dj")
  (file-names "dj" "djot")
  (grammar djot)
  (block-comments ("{%" "%}"))
  (brackets ("(" ")") ("[" "]") ("{" "}")))
