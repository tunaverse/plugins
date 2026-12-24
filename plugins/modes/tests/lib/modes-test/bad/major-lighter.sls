#!tuna
(plugin (modes-test bad major-lighter))
(import (modes) (modes-test text))

(modes:define-major-mode bad (keymap modes-test/text:keymap) (hook modes-test/text:mode-hook) (lighter 'x))
