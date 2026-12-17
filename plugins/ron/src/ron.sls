#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in RON buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on ron:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "RON")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "ron"
  (mode mode)
  (file-names "ron"))
