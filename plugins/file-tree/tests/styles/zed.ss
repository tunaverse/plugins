#!tuna
(import (tuna) (options) (keys))

(use-plugin file-tree
  (config
    (options:set! file-tree:roots '("~/Code/app" "~/Code/library" "~/notes"))
    (keys:bind! file-tree:file-keymap "<mouse-1>" file-tree:find-file)))
(use-plugin sidebar
  (config
    (options:set! sidebar:side 'right)
    (sidebar:add! "Project" 'files file-tree:buffer)))
