#!tuna
(import (buffers) (layout-tree) (sidebar))

(define (notes) (or (buffers:find " *Notes*") (buffers:make " *Notes*" "notes\n")))

(sidebar:add! layout-tree:buffer "Layout" 'layout)
(sidebar:add! notes "Notes" 'notebook)
