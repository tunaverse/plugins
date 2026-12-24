#!tuna
(import (tuna) (test) (layout) (design-tokens) (inter) (codicons) (material-icons) (file-tree) (file-tree-test) (icons-test scaled))

(file-tree-test:make! "~/p/src/" "~/p/src/b.txt" "~/p/a.unknown")
(define b (file-tree-test:plant! "Scaled" '("~/p") '("~/p/src" "~/p/a.unknown")))
(file-tree-test:open! b "~/p/src" '("~/p/src" "~/p/src/b.txt" "~/p/a.unknown"))

(define page (icons-test/scaled:open!))

(test "at any text scale the icons and chevrons are as large beside their row's text, in its middle and clear of each other"
  (let ([measured (icons-test/scaled:at-scales page (layout:selected-view) ".ui-tree-row" ".ui-tree-label .line")])
    (check-equal? '(((123 123) (123) (123)) ((123 123) (123) (123)) ((123 123) (123) (123))) (icons-test/scaled:sizes measured))
    (check-equal? '(() () ()) (icons-test/scaled:wrong measured))))
