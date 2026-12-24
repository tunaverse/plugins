#!tuna
(plugin (modes-test bad major-no-keymap))
(import (modes) (modes-test text))

(modes:define-major-mode bad (hook modes-test/text:mode-hook))
