#!tuna
(import (tuna) (test) (test-runner) (test-user) (sidebar) (layout) (layout-split) (layout-tabs) (buffers) (document) (views)
        (hooks) (timers) (sidebar-test panels))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define notes sidebar-test/panels:notes)
(define view sidebar-test/panels:view)

(define user (layout:selected-view))
(views:set-buffer! user (buffers:make "*scratch*" "text\n"))

(define (bar) (layout-tabs:side-tabs (layout:direction left) 50))
(define (collapsed?) (and (document:node-attribute (bar) 'collapsed #f) #t))
(define (shown) (map (lambda (v) (buffers:name (views:buffer v))) (layout:views)))

(sidebar:add! "Explorer" 'files files outline)
(sidebar:add! "Notes" 'notebook notes)
(timers:sleep 0)

(define selections 0)
(hooks:add! layout:selection-changed (lambda (new old) (set! selections (+ selections 1))))

(define (display! buffer)
  (let ([recent (buffers:all)])
    (check (eq? (view buffer) (layout:display-buffer buffer)))
    (test-user:settle)
    (check (eq? user (layout:selected-view)))
    (check-equal? recent (buffers:all))
    (check-equal? 0 selections)))

(test "a buffer displayed in a collapsed sidebar opens it at the buffer's panel, and the selection stays"
  (check-equal? '(#t ("*scratch*")) (list (collapsed?) (shown)))
  (display! (notes))
  (check-equal? '(#f (" *Notes*" "*scratch*")) (list (collapsed?) (shown))))

(test "a buffer displayed behind another panel comes to the front"
  (display! (outline))
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown)))

(test "a view collapsed under its header expands, and the other views keep their sizes"
  (layout-tabs:set-collapsed! (bar) #t)
  (layout:set-part-attribute! (layout:view-node (view (outline))) 'collapsed #t)
  (layout:set-part-attribute! (layout:view-node (view (files))) 'weight 3)
  (display! (outline))
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown))
  (check-equal? 3 (sidebar-test/panels:attribute (files) 'weight)))

(test "an item the configuration gains leaves the front panel in front, and a collapsed sidebar collapsed"
  (define (extra name) (lambda () (or (buffers:find name) (buffers:make name ""))))
  (sidebar:add! "One" 'files (extra "one"))
  (timers:sleep 0)
  (check-equal? '(" *Files*" " *Symbols*" "*scratch*") (shown))
  (layout-tabs:set-collapsed! (bar) #t)
  (sidebar:add! "Two" 'files (extra "two"))
  (timers:sleep 0)
  (check-equal? '(#t ("*scratch*")) (list (collapsed?) (shown))))
