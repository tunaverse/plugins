#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (views) (timers)
        (sidebar-test items))

(buffers:make "*scratch*" "")

(timers:sleep 0)

(test "the user closes the sidebar and shows the layout tree in his own view"
  (layout:delete-part! (layout:region-of (layout-tabs:side-tabs (layout:direction left) 50)))
  (layout:switch-to-buffer (layout-tree:buffer))
  (check-equal? #f (layout-tabs:side-tabs (layout:direction left) 50))
  (check (eq? (layout-tree:buffer) (views:buffer (layout:selected-view))))
  (timers:sleep 0)
  (call-with-output-file (string-append (getenv "HOME") "/expected.ss")
    (lambda (p) (write (views:id (layout:selected-view)) p))))
