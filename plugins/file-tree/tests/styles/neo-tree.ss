(import (tuna) (options) (hooks) (keys) (commands) (buffers) (views) (layout) (layout-float) (files) (ui) (file-operations))

(use-plugin file-tree)

(define (first-project view roots)
  (if (null? roots) (file-tree:project-root view roots) roots))

(options:set! file-tree:roots first-project)

(commands:define-command (tree-here)
  "Shows the file tree in place of the buffer in this view."
  (layout:switch-to-buffer (file-tree:buffer)))

(commands:define-command (tree-in-float)
  "Shows the file tree in a float, which opening a file closes."
  (layout:select! (layout-float:display-palette (file-tree:buffer) 4/5)))

(define (close-tree-float view previous)
  (when (and previous (layout:popup-node previous) (eq? (views:buffer previous) (file-tree:buffer)))
    (layout-float:close! previous)))

(commands:define-command (set-root)
  "Makes the folder at point the tree's one root."
  (options:set-local! file-tree:roots (list (files:directory))))

(commands:define-command (root-up)
  "Makes the folder above the root the tree's one root."
  (let ([root (ui:tree-row-key (car (ui:tree-rows (buffers:current))))])
    (options:set-local! file-tree:roots (list (path-parent root)))))

(hooks:add! layout:selection-changed close-tree-float)
(keys:bind! keys:global "C-c n" tree-here)
(keys:bind! keys:global "C-c f" tree-in-float)
(for-each (lambda (binding) (keys:bind! file-tree:keymap (car binding) (cdr binding)))
  (list (cons "." set-root) (cons "DEL" root-up) (cons "H" file-tree:toggle-omit)
        (cons "j" ui:tree-next-row) (cons "k" ui:tree-previous-row) (cons "h" ui:tree-collapse) (cons "l" ui:tree-expand)
        (cons "a" file-operations:make-file) (cons "A" file-operations:make-folder) (cons "r" file-operations:rename)
        (cons "d" file-operations:delete)))
