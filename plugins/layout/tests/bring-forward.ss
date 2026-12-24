#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (layout-split) (layout-tabs) (views) (buffers) (hooks) (commands)
        (layout-test parts))

(define atom layout-test/parts:atom)
(define names layout-test/parts:names)
(define order layout-test/parts:order-names)

(define a #f)
(define b #f)
(define c #f)
(define d #f)
(define e #f)

(define (start! collapsed)
  (set! a (layout-test/parts:view-named "a"))
  (set! b (layout-test/parts:view-named "b"))
  (set! c (layout-test/parts:view-named "c"))
  (set! d (layout-test/parts:view-named "d"))
  (set! e (layout-test/parts:view-named "e"))
  (layout-test/parts:set-parts!
    (layout-split:container '((direction . row))
      (layout-split:container '((direction . column)) (atom a) (atom e))
      (layout-tabs:container collapsed (atom b)
        (layout-split:container '((direction . column) (headers . #t)) (atom c)
          (layout-tabs:container collapsed (atom (layout-test/parts:view-named "f")) (atom d))))))
  (layout:select! e)
  (layout:select! a)
  (test-user:settle))

(define selections 0)
(hooks:add! layout:selection-changed (lambda (view previous) (set! selections (+ selections 1))))

(test "every container around the view shows it, nested and collapsed ones too, and the selection and the buffers' order stay"
  (for-each
    (lambda (collapsed)
      (start! collapsed)
      (set! selections 0)
      (let ([recent (buffers:all)])
        (layout:bring-forward! d)
        (test-user:settle)
        (check-equal? '("a" "e" "c" "d") (names))
        (check-equal? "a" (layout-test/parts:selected-name))
        (check-equal? '("a" "d" "e") (list-head (order) 3))
        (check-equal? recent (buffers:all))
        (check-equal? 0 selections)))
    '(() ((collapsible . #t) (collapsed . #t)))))

(test "a view collapsed under its header expands"
  (start! '())
  (layout:bring-forward! d)
  (layout:set-part-attribute! (layout:view-node c) 'collapsed #t)
  (check-equal? '("a" "e" "d") (names))
  (layout:bring-forward! c)
  (check-equal? '("a" "e" "c" "d") (names)))

(test "a view zoomed in another region stays zoomed"
  (start! '())
  (let ([panel (layout-test/parts:named "panel")] [front (layout-test/parts:named "front")])
    (let* ([display (layout-tabs:display-in-side-tabs (layout:direction left) 50 '(columns 20))] [front (display front)] [panel (display panel)])
      (commands:run layout:zoom)
      (check-equal? '("front" "a") (names))
      (layout:bring-forward! panel)
      (check-equal? '("panel" "a") (names))
      (check (eq? a (layout:zoomed-view)))
      (layout:bring-forward! d)
      (check (eq? a (layout:zoomed-view)))
      (layout:zoom #f))))

(test "bringing a tab forward is no step of the window history, and a step back keeps the tab in front"
  (start! '())
  (check-equal? '((layout:history-back "no more back history in this region"))
    (test-runner:shown-reports-during (lambda () (test-user:press! "C-c <left>"))))
  (test-user:press! "C-x 2")
  (layout:bring-forward! d)
  (test-user:press! "C-c <left>")
  (check-equal? '("a" "e" "c" "d") (names))
  (check-equal? '((layout:history-back "no more back history in this region"))
    (test-runner:shown-reports-during (lambda () (test-user:press! "C-c <left>")))))

(test "the selected view brought forward changes nothing, and a view in another tab of the selected view's tabs stays hidden"
  (start! '())
  (let ([before (order)])
    (layout:bring-forward! a)
    (check-equal? before (order)))
  (layout:select! b)
  (layout:bring-forward! d)
  (check-equal? '("a" "e" "b") (names))
  (check-equal? "b" (layout-test/parts:selected-name)))

(test "bring-forward! takes a view in the layout"
  (check-raises (test-runner:raised-with 'layout:bring-forward! "not a view") (layout:bring-forward! 'nothing))
  (check-raises (test-runner:raised-with 'layout:bring-forward! "not a view in the layout")
                (layout:bring-forward! (layout-test/parts:view-named "a"))))
