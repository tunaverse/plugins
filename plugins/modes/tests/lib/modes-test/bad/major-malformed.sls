#!tuna
(plugin (modes-test bad major-malformed))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap modes-test/text:keymap) (hook))
