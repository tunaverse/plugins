#!tuna
(import (test) (sidebar) (layout) (buffers) (document) (views) (status-line) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define panels sidebar-test/panels:panels)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files files outline)
(timers:sleep 0)

(test "after a restart the layout is as the user left it, its sizes and what was collapsed included, and neither view has a status line"
  (check-equal? (call-with-input-file (string-append (getenv "HOME") "/expected.ss") read)
                (car (document:datums (buffers:document layout:buffer))))
  (check-equal? '(("Explorer" files ("Files" ("Symbols")))) (panels))
  (check-equal? '(#f #f) (map (lambda (b) (views:with-view (view b) (status-line:visible))) (list (files) (outline)))))
