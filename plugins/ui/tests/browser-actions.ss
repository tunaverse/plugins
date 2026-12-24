#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (haml) (design-tokens) (editing) (layout) (layout-split) (options) (views) (buffers)
        (document) (ui) (ui-test forest) (ui-test staging))

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))
(define (box e) (test-browser:call (lambda () (element-box e))))
(define (style e property) (test-browser:call (lambda () (element-style e property))))

(define b (ui-test/forest:show! (ui-test/staging:tree "*staging*" "a" "b" "a rather long name that a narrow view cuts off before its end, however wide its letters are" "d")))

(define v (layout:selected-view))

(define (row-elements view selector)
  (query (format "#view-~a .ui-tree-row~a" (views:id view) selector)))

(define (actions view k) (row-elements view (format "[aria-posinset=\"~a\"] .ui-action" k)))

(define (shown-actions view)
  (test-browser:wait-for-applied page)
  (map (lambda (k) (length (remp (lambda (a) (equal? "none" (style a "display"))) (actions view k))))
       '(1 2 3 4)))

(define (letters view) (map (lambda (e) (rectangle-x (box e))) (row-elements view " .letter")))

(define (hover! e) (test-browser:call (lambda () (element-hover! e))))

(test "a row's actions show under the pointer and at point in the selected view, and nowhere else, and move no letter"
  (ui-test/forest:go! "a")
  (test-browser:press! page "C-x 2")
  (let* ([other (find (lambda (u) (not (eq? u v))) (layout:views))] [at-rest (letters v)])
    (check-equal? '((2 0 0 0) (0 0 0 0)) (list (shown-actions v) (shown-actions other)))
    (hover! (list-ref (row-elements v "") 2))
    (check-equal? '((2 0 2 0) (0 0 0 0)) (list (shown-actions v) (shown-actions other)))
    (check-equal? at-rest (letters v))
    (check (apply = at-rest))
    (hover! (list-ref (row-elements other "") 1))
    (check-equal? '((2 0 0 0) (0 2 0 0)) (list (shown-actions v) (shown-actions other)))
    (layout:delete-part! (layout:view-node other))))

(define (tops) (test-browser:wait-for-applied page) (map (lambda (e) (rectangle-y (box e))) (row-elements v "")))

(test "a row's actions make it no higher where its text is small"
  (options:set! views:text-scale -2)
  (let ([at-rest (tops)])
    (check (< (- (cadr at-rest) (car at-rest)) 20))
    (hover! (cadr (row-elements v "")))
    (check-equal? at-rest (tops)))
  (options:unset! views:text-scale))

(test "a click on an action runs it on its row, and leaves point and the selection of text alone"
  (hover! (cadr (row-elements v "")))
  (test-browser:click! page (cadr (actions v 2)))
  (test-browser:wait-for-applied page)
  (check-equal? '(((stage "b")) "a" ()) (list (ui-test/staging:ran) (ui-test/forest:at) (views:region-bounds v))))

(test "a tree's rows reach both edges of its view, and no room is kept for a scroll bar while nothing scrolls"
  (let ([view (box (car (query (format "#view-~a" (views:id v)))))] [row (box (car (row-elements v "")))])
    (check-equal? 4 (exact (round (- (rectangle-x row) (rectangle-x view)))))
    (check-equal? 4 (exact (round (- (+ (rectangle-x view) (rectangle-width view)) (+ (rectangle-x row) (rectangle-width row))))))))

(define (media! page feature value)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Emulation.setEmulatedMedia"
        (list (cons "features" (vector (list (cons "name" feature) (cons "value" value)))))))))

(test "under forced colours an action stands out from its row's text, on a marked row too"
  (media! page "forced-colors" "active")
  (hover! (caddr (row-elements v "")))
  (let ([action (cadr (actions v 3))] [label (car (row-elements v " .ui-tree-label"))])
    (check (not (equal? (style label "color") (style action "color"))))
    (ui:set-tree-mark! b (ui:tree-row-key (caddr (ui:tree-rows b))) #\*)
    (test-browser:wait-for-applied page)
    (check-equal? (style (list-ref (row-elements v " .ui-tree-label") 2) "color") (style action "color"))
    (check (not (equal? (style (caddr (row-elements v "")) "background-color") (style action "color")))))
  (ui:tree-unmark-all b)
  (media! page "forced-colors" "none"))

(define (cdp! method . fields) (test-browser:call (lambda () (cdp-call (page-session page) method fields))))

;; The browser makes a tap's mouse events itself, as on a phone.
(define (tap! e)
  (let ([r (box e)])
    (cdp! "Input.dispatchTouchEvent" (cons "type" "touchStart")
      (cons "touchPoints" (vector (list (cons "x" (+ (rectangle-x r) (/ (rectangle-width r) 2.0))) (cons "y" (+ (rectangle-y r) (/ (rectangle-height r) 2.0)))))))
    (cdp! "Input.dispatchTouchEvent" (cons "type" "touchEnd") (cons "touchPoints" (vector)))))

(test "on a touch screen a tap shows the actions of the row tapped and of no other, and a second tap runs one"
  (ui-test/forest:go! "a")
  (cdp! "Emulation.setDeviceMetricsOverride" (cons "width" 390) (cons "height" 700) (cons "deviceScaleFactor" 1) (cons "mobile" #t))
  (cdp! "Emulation.setTouchEmulationEnabled" (cons "enabled" #t))
  (tap! (cadr (row-elements v " .ui-tree-label")))
  (test-runner:wait-until (lambda () (equal? "b" (ui-test/forest:at))))
  (check-equal? '((0 2 0 0) ()) (list (shown-actions v) (ui-test/staging:ran)))
  (tap! (cadr (actions v 2)))
  (test-runner:wait-for-value '(((stage "b"))) (lambda () (let ([ran (ui-test/staging:ran)]) (list ran))))
  (check-equal? '(0 2 0 0) (shown-actions v)))

;; Hover stays on what was tapped last, but the browser drops it at some
;; redraws, so a pointer holds it here.
(test "on a touch screen a row that hover rests on shows no actions for it"
  (hover! (cadddr (row-elements v "")))
  (check-equal? 1 (length (row-elements v ":hover")))
  (check-equal? '(0 2 0 0) (shown-actions v)))
