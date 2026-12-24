#!tuna
(plugin (modes-test bad major-no-hook))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap modes-test/text:keymap))
