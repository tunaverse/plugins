#!tuna
(import (tuna) (test) (layout) (design-tokens) (inter) (codicons) (material-icons) (git-changes) (git-changes-test) (icons-test scaled))

(git-changes-test:init! "scaled" "a.txt")
(git-changes-test:edit! "scaled/a.txt")
(git-changes-test:visit! "scaled/a.txt")
(git-changes-test:show!)

(define page (icons-test/scaled:open!))

(test "at any text scale the icons and chevrons are as large beside their row's text, in its middle and clear of the name"
  (let ([measured (icons-test/scaled:at-scales page (layout:selected-view) ".ui-tree-row" ".ui-tree-label .line")])
    (check-equal? '(((123) (123)) ((123) (123)) ((123) (123))) (icons-test/scaled:sizes measured))
    (check-equal? '(() () ()) (icons-test/scaled:wrong measured))))
