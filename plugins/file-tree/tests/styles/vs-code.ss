#!tuna
(import (tuna) (options) (keys))

(use-plugin file-operations)
(use-plugin file-tree
  (config
    (options:set! file-tree:roots '("~/Code/app" "~/Code/library"))
    (keys:bind! file-tree:keymap "<f2>" file-operations:rename)
    (keys:bind! file-tree:keymap "<delete>" file-operations:delete)
    (keys:bind! keys:global "C-E" file-tree:show)))
(use-plugin outline-list)
(use-plugin sidebar
  (config
    (sidebar:add! "Explorer" 'files file-tree:buffer outline-list:buffer)
    (keys:bind! keys:global "C-b" sidebar:toggle)))
