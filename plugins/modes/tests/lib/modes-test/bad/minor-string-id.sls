#!tuna
(plugin (modes-test bad minor-string-id))
(import (modes) (modes-test text))

(modes:define-minor-mode "bad" "Bad.")
