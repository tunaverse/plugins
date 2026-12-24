#!tuna
(import (test) (test-user) (layout) (layout-tree) (buffers) (views) (layout-tree-test) (layout-tree-test windows))

(test "after a restart the views hold the same trees, each drawn from the layout of now and open again"
  (check (layout-tree:buffer))
  (test-user:settle)
  (check-equal? (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read)
                (map (lambda (tree) (views:id (layout:find-view tree))) (list (layout-tree:buffer) layout-tree-test/windows:tree)))
  (check-equal? '("Your windows" "*scratch*") (layout-tree-test:titles layout-tree-test/windows:tree))
  (let ([titles (layout-tree-test:titles (layout-tree:buffer))])
    (check-equal? "Screen" (car titles))
    (check (member "*scratch*" titles))
    (check (member "Windows" titles))))
