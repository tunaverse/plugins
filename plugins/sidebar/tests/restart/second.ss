#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views) (status-line) (timers)
        (sidebar-test items))

(timers:sleep 0)

(define expected (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read))

(test "after a restart the layout is as the user left it, the registered buffers fill their tabs, and their panels show no status line"
  (check-equal? (car expected) (car (document:datums (buffers:document layout:buffer))))
  (check-equal? (cadr expected) (views:id (layout:selected-view)))
  (check (eq? (layout-tree:buffer) (views:buffer (layout:find-view (layout-tree:buffer)))))
  (check (eq? (sidebar-test/items:notes) (views:buffer (layout:find-view (sidebar-test/items:notes)))))
  (check-equal? '(#f #f) (map (lambda (b) (views:with-view (layout:find-view b) (status-line:visible)))
                              (list (layout-tree:buffer) (sidebar-test/items:notes)))))
