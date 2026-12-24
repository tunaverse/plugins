#!tuna
(plugin (keys-test unbinder))
(import (keys))

(keys:unbind! keys:global "C-c q n")
