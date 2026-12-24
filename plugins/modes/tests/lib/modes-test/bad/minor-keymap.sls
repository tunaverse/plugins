#!tuna
(plugin (modes-test bad minor-keymap))
(import (modes) (modes-test text))

(modes:define-minor-mode bad "Bad." (keymap 5))
