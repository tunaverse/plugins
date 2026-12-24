#!tuna
(import (test) (test-user) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views) (timers)
        (sidebar-test items))

(buffers:make "*scratch*" "")

(timers:sleep 0)

(test "the user closes the layout tree's tab"
  (layout:select! (layout:find-view (layout-tree:buffer)))
  (test-user:press! "C-x t 0")
  (check-equal? '(" *Notes*")
                (map (lambda (c) (buffers:name (views:buffer (layout:part-view c))))
                     (layout-tabs:tabs (layout-tabs:side-tabs (layout:direction left) 50))))
  (timers:sleep 0))
