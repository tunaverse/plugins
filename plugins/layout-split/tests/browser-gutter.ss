(import (tuna) (test) (test-browser) (cdp page) (layout) (layout-split) (views) (buffers) (document)
        (layout-split-test parts))

(define atom layout-split-test/parts:atom)
(define named layout-split-test/parts:named)
(define set-parts! layout-split-test/parts:set-parts!)

(define page (test-browser:open (page-options [width 1000] [height 700])))

(define (gutter-of v)
  (test-browser:call
    (lambda () (element-style (car (page-query page (format "#view-~a" (views:id v)))) "scrollbar-gutter"))))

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
