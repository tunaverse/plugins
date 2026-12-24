#!tuna
(import (tuna) (options) (keys) (views) (files))

(use-plugin file-tree)
(use-plugin sidebar
  (config
    (sidebar:add! "Folder" 'files file-tree:buffer)
    (keys:bind! keys:global "C-x C-n" sidebar:toggle)))

(define (current-folder view roots)
  (if (files:path (views:buffer view)) (list (files:directory)) roots))

(options:set! file-tree:roots current-folder)
