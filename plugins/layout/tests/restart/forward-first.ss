#!tuna
(import (test) (layout) (layout-split) (layout-tabs) (views) (buffers) (document) (timers) (layout-test parts))

(define a (layout-test/parts:view-named "a"))
(define c (layout-test/parts:view-named "c"))
(define saved-tree #f)

(test "bringing a tab forward changes nothing in the layout's text"
  (layout-test/parts:set-parts!
    (layout-split:container '((direction . row)) (layout-test/parts:atom a)
      (layout-tabs:container '() (layout-test/parts:atom (layout-test/parts:view-named "b")) (layout-test/parts:atom c))))
  (layout:select! a)
  (set! saved-tree (layout-test/parts:tree))
  (layout:bring-forward! c)
  (check-equal? saved-tree (layout-test/parts:tree))
  (check-equal? '("a" "c") (layout-test/parts:names)))

(timers:sleep 0)
