#!tuna
(plugin (modes-test bad major-twice))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap modes-test/text:keymap) (hook modes-test/text:mode-hook) (keymap modes-test/text:keymap))
