#!tuna
(import (languages) (modes) (prog) (hooks) (tables))

(tables:define-table keymap "Keys in DUST buffers.")

(hooks:define-hook mode-hook "Called in each buffer that turns on dust:mode.")

(modes:define-major-mode mode
  (parent prog:mode)
  (lighter "DUST")
  (keymap keymap)
  (hook mode-hook))

(languages:define-language "dust"
  (mode mode)
  (file-names "dust"))
