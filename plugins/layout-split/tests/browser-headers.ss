#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (design-tokens) (layout) (layout-split) (views) (document) (layout-split-test parts))

(define atom layout-split-test/parts:atom)
(define set-parts! layout-split-test/parts:set-parts!)

(define (fresh name) (views:make (layout-split-test/parts:named name)))

(define page (test-browser:open (page-options [width 800] [height 600] [color-scheme (color-scheme light)])))

(define (divider-before view)
  (let ([selector (format ".split-divider[data-at=\"~a\"]" (document:node-start (layout:view-node view)))])
    (car (test-browser:call (lambda () (page-query page selector))))))

(define (style element property) (test-browser:call (lambda () (element-style element property))))

;; element-hover! waits for the element to take the pointer, which a
;; divider that cannot move never does.
(define (mouse! element type . fields)
  (test-browser:call
    (lambda ()
      (let ([r (element-box element)])
        (cdp-call (page-session page) "Input.dispatchMouseEvent"
          (cons* (cons "type" type) (cons "x" (+ (rectangle-x r) (/ (rectangle-width r) 2.0)))
                 (cons "y" (+ (rectangle-y r) (/ (rectangle-height r) 2.0))) fields))))))

(define unlit "rgba(0, 0, 0, 0)")

(test "the divider beside a collapsed part takes no light and no resize pointer, hovered or pressed, while one between expanded parts does"
  (let ([a (fresh "a")] [b (fresh "b")] [c (fresh "c")])
    (set-parts! (layout-split:container '((direction . column) (headers . #t)) (atom a) (atom b) (atom c '(collapsed . #t))))
    (layout:select! b)
    (test-browser:wait-for-applied page)
    (mouse! (divider-before b) "mouseMoved")
    (check (not (equal? unlit (style (divider-before b) "background-color"))))
    (check-equal? "row-resize" (style (divider-before b) "cursor"))
    (let ([fixed (divider-before c)])
      (define (check-plain)
        (check-equal? (list unlit "none") (list (style fixed "background-color") (style fixed "background-image")))
        (check (not (equal? "row-resize" (style fixed "cursor")))))
      (mouse! fixed "mouseMoved")
      (check-plain)
      (mouse! fixed "mousePressed" (cons "button" "left") (cons "clickCount" 1))
      (check-plain)
      (mouse! fixed "mouseReleased" (cons "button" "left") (cons "clickCount" 1)))))
