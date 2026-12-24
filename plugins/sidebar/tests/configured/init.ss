#!tuna
(import (tuna) (buffers) (layout) (options))

(define (notes) (or (buffers:find " *Notes*") (buffers:make " *Notes*" "notes\n")))

(define (todo) (or (buffers:find " *Todo*") (buffers:make " *Todo*" "todo\n")))

(use-plugin layout-tree)

(use-plugin sidebar
  (config
    (options:set! sidebar:side (layout:direction right) sidebar:size '(columns 25))
    (sidebar:add! "Layout" 'layout layout-tree:buffer)
    (sidebar:add! "Notes" 'notebook notes)
    (sidebar:add! "Todo" 'file todo)))
