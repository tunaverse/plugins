#!tuna
(import (tuna) (test) (test-browser) (cdp) (cdp page) (layout) (layout-split) (views) (buffers) (document)
        (layout-split-test parts) (views-test box))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define set-parts! layout-split-test/parts:set-parts!)

(define page (test-browser:open (page-options [width 1000] [height 700])))

(views-test/box:install! page)

;; The box that scrolls is in the shadow root of the view's element.
(define (gutter-of v)
  (let ([js (format "getComputedStyle(scrollBox(document.getElementById('view-~a'))).scrollbarGutter" (views:id v))])
    (cdr (assoc "value"
                (cdr (assoc "result"
                            (test-browser:call
                              (lambda ()
                                (cdp-call (page-session page) "Runtime.evaluate"
                                  (list (cons "expression" js) (cons "returnByValue" #t)))))))))))

(define (show! parts)
  (set-parts! parts)
  (layout:select! (car (layout:views)))
  (test-browser:wait-for-applied page))

(test "a view in a column's part that fits its content keeps no gutter for a scroll bar, which it never shows; the others keep theirs"
  (let ([a (views:make (named "a"))] [b (views:make (named "b"))] [c (views:make (named "c"))] [d (views:make (named "d"))])
    (show! (layout-split:container '((direction . column))
             (atom a)
             (atom b '(size . content))
             (layout-split:container '((direction . row)) (atom c) (atom d '(size . content)))))
    (check-equal? '("stable" "auto" "stable" "stable") (map gutter-of (list a b c d)))))
