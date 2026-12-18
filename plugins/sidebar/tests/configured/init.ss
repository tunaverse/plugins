(import (tuna) (buffers) (layout) (options))

(define (notes) (or (buffers:find " *Notes*") (buffers:make " *Notes*" "notes\n")))

(define (todo) (or (buffers:find " *Todo*") (buffers:make " *Todo*" "todo\n")))

(use-plugin layout-tree)

(use-plugin sidebar
  (config
    (options:set! sidebar:side (layout:direction right) sidebar:size '(columns 25))
    (sidebar:add! layout-tree:buffer "Layout" 'layout)
    (sidebar:add! notes "Notes" 'notebook)
    (sidebar:add! todo "Todo" 'file)))
