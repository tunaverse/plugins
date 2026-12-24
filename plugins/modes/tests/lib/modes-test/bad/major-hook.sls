#!tuna
(plugin (modes-test bad major-hook))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap modes-test/text:keymap) (hook 5))
