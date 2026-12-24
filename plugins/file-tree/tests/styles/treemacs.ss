#!tuna
(import (tuna) (options) (keys) (commands) (views) (layout) (layout-split) (files) (ui) (file-operations))

(use-plugin file-tree
  (config
    (options:set! file-tree:roots '(("Tuna" . "~/Code/tuna") ("Notes" . "~/notes")))))
(use-plugin sidebar
  (config
    (sidebar:add! "Treemacs" 'files file-tree:buffer)
    (keys:bind! keys:global "M-0" sidebar:focus)))

(define (open-split direction)
  (let ([b (files:visit (ui:tree-row-key (ui:chosen-tree-row)))])
    (layout:select! (layout-split:split-view! (layout:other-view-for b) direction b))))

(commands:define-command (open-below)
  "Opens the file at point in a new view below the one used last."
  (open-split (layout-split:direction column)))

(commands:define-command (open-right)
  "Opens the file at point in a new view to the right of the one used last."
  (open-split (layout-split:direction row)))

(keys:unbind! file-tree:keymap "o")
(for-each (lambda (binding) (keys:bind! file-tree:keymap (car binding) (cdr binding)))
  (list (cons "u" ui:tree-up) (cons "h" ui:tree-collapse) (cons "l" ui:tree-expand)
        (cons "o v" open-below) (cons "o h" open-right) (cons "P" file-tree:display-file)
        (cons "c d" file-operations:make-folder) (cons "d" file-operations:delete)
        (cons "m" file-operations:rename) (cons "y f" file-operations:copy) (cons "y n" file-operations:copy-names-as-kill)
        (cons "t h" file-tree:toggle-omit)))
