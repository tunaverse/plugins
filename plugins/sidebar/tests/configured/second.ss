#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views))

(test "after a restart the saved tabs hold the buffers the configuration registered, and nothing was placed again"
  (check-equal? (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read)
                (car (document:datums (buffers:document layout:buffer))))
  (check (eq? (layout-tree:buffer) (views:buffer (layout:find-view (layout-tree:buffer)))))
  (check-equal? '(" *Notes*" " *Todo*")
                (map (lambda (name) (buffers:name (views:buffer (layout:find-view (buffers:find name))))) '(" *Notes*" " *Todo*"))))
