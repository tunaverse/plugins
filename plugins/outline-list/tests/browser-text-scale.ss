#!tuna
(import (tuna) (test) (test-user) (modes) (buffers) (layout) (design-tokens) (inter) (codicons) (outline) (outline-list) (outline-test toy) (icons-test scaled))

(define cart (buffers:make "cart.toy" "class Cart\n  method total\n"))
(modes:set-major-mode outline-test/toy:mode cart)
(layout:switch-to-buffer cart)
(outline-list:show)
(test-user:settle)

(define page (icons-test/scaled:open!))

(test "at any text scale the icons and chevrons are as large beside their row's text, in its middle and clear of each other"
  (let ([measured (icons-test/scaled:at-scales page (layout:selected-view) ".ui-tree-row" ".outline-list-name .line")])
    (check-equal? '(((123 123) (123)) ((123 123) (123)) ((123 123) (123))) (icons-test/scaled:sizes measured))
    (check-equal? '(() () ()) (icons-test/scaled:wrong measured))))
