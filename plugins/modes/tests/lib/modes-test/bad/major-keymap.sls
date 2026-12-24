#!tuna
(plugin (modes-test bad major-keymap))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap 1) (hook modes-test/text:mode-hook))
