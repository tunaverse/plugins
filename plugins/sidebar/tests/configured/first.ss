#!tuna
(import (test) (sidebar) (layout) (layout-tabs) (buffers) (document) (views))

(define (tab-names tabs) (map (lambda (c) (buffers:name (views:buffer (layout:part-view c)))) (layout-tabs:tabs tabs)))

(test "on a fresh start every item is a tab of one sidebar on the right, in the order registered, at the configured size"
  (let ([tabs (layout-tabs:side-tabs (layout:direction right) 50)])
    (check-equal? '(" *Layout*" " *Notes*" " *Todo*") (tab-names tabs))
    (check-equal? '(right #t) (map (lambda (k) (document:node-attribute tabs k #f)) '(strip collapsed)))
    (check-equal? '(columns 25) (document:node-attribute (layout:region-of tabs) 'size #f))
    (check-equal? #f (layout-tabs:side-tabs (layout:direction left))))
  (call-with-output-file (string-append (getenv "HOME") "/expected.ss")
    (lambda (p) (write (car (document:datums (buffers:document layout:buffer))) p))))
