#!tuna
(import (test) (test-user) (layout) (layout-split) (layout-tree) (buffers) (views) (timers) (layout-tree-test) (layout-tree-test windows))

(define notes (or (buffers:find "*scratch*") (buffers:make "*scratch*" "")))

(test "a tree of the screen and one of the user's windows stand in views, a container of each closed"
  (layout:switch-to-buffer notes)
  ((layout-split:display-at-side (layout:direction left) 50 '(columns 30)) (layout-tree:buffer))
  ((layout-split:display-at-side (layout:direction right) 40 '(columns 30)) layout-tree-test/windows:tree)
  (test-user:settle)
  (layout-tree-test:close! (layout-tree:buffer) "Your windows")
  (test-user:settle)
  (check-equal? '("Your windows" "*scratch*") (layout-tree-test:titles layout-tree-test/windows:tree))
  (timers:sleep 0)
  (call-with-output-file (string-append (getenv "HOME") "/expected.ss")
    (lambda (p) (write (map (lambda (tree) (views:id (layout:find-view tree))) (list (layout-tree:buffer) layout-tree-test/windows:tree)) p))))
