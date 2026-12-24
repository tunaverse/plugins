#!tuna
(plugin (completion-annotations-test gestures))
(import (commands) (keys) (hooks) (modes) (tables))

(commands:define-command (wave)
  "Waves a hand.
Only the first line of this shows beside the command."
  (void))

(commands:define-command (nod)
  "Nods."
  (void))

(tables:define-table keymap "Keys in gesture buffers.")
(hooks:define-hook mode-hook "Called in each buffer that turns on gesture mode.")
(modes:define-major-mode mode (lighter "Gestures") (keymap keymap) (hook mode-hook))

(commands:define-command (bow) "Bows." (void))

(keys:bind! keymap "C-c b" bow)
(keys:bind! keys:global "C-c w" wave)
