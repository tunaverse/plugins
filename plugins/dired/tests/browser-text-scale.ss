#!tuna
(import (tuna) (test) (layout) (design-tokens) (jetbrains-mono) (codicons) (material-icons) (dired) (dired-test) (icons-test scaled))

(dired-test:touch! "d/a.unknown" "x\n")
(dired-test:folder! "d/src")
(layout:switch-to-buffer (dired:visit (dired-test:home-path "d")))
(dired:open (dired-test:home-path "d"))

(define page (icons-test/scaled:open!))

(test "at any text scale the icons are as large beside their row's text, in its middle and clear of the name"
  (let ([measured (icons-test/scaled:at-scales page (layout:selected-view) ".dired-entry" ".dired-name .line")])
    (check-equal? '(((114) (114) (114) (114)) ((114) (114) (114) (114)) ((114) (114) (114) (114))) (icons-test/scaled:sizes measured))
    (check-equal? '(() () ()) (icons-test/scaled:wrong measured))))
