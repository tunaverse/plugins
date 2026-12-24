#!tuna
(import (buffers))

(buffers:make "*scratch*" "")

(import (test) (sidebar) (layout) (layout-tabs) (views) (document) (timers) (sidebar-test items))

(define (gained) (or (buffers:find " *Gained*") (buffers:make " *Gained*" "")))
(sidebar:add! "Gained" 'files gained)
(timers:sleep 0)

(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(test "the start leaves the sidebar collapsed, and opening it shows Notes"
  (let ([bar (layout-tabs:side-tabs (layout:direction left) 50)])
    (check-equal? '(#t 3) (list (document:node-attribute bar 'collapsed #f) (length (layout-tabs:tabs bar)))))
  (check-equal? '("*scratch*") (shown))
  (sidebar:toggle)
  (check-equal? '(" *Notes*" "*scratch*") (shown)))
