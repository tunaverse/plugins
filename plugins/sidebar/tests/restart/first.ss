#!tuna
(import (test) (test-user) (sidebar) (layout) (layout-tabs) (layout-tree) (buffers) (document) (views) (timers)
        (sidebar-test items))

(buffers:make "*scratch*" "")

(timers:sleep 0)

(define (expected-file) (string-append (getenv "HOME") "/expected.ss"))

(test "the user opens Notes, moves its tab before the layout tree's and widens the sidebar"
  (layout:select! (layout:find-view (sidebar-test/items:notes)))
  (test-user:press! "C-x w w J RET")
  (test-user:press! "C-x }")
  (let ([tabs (layout-tabs:side-tabs (layout:direction left) 50)])
    (check-equal? '(" *Notes*" " *Layout*")
                  (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs tabs)))
    (check-equal? '(columns 41) (document:node-attribute (layout:region-of (layout:selected-view)) 'size #f))
    (check-equal? #f (document:node-attribute tabs 'collapsed #f)))
  (timers:sleep 0)
  (call-with-output-file (expected-file)
    (lambda (p)
      (write (list (car (document:datums (buffers:document layout:buffer))) (views:id (layout:selected-view))) p))))
