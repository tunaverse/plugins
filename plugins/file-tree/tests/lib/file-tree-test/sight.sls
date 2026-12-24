#!tuna
(plugin (file-tree-test sight))
(import (test-browser) (cdp page) (design-tokens) (views))

(define %page #f)

(define (open-page!)
  (set! %page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)]))))

(define (%box selector)
  (let ([found (test-browser:call (lambda () (page-query %page selector)))])
    (and (pair? found) (test-browser:call (lambda () (element-box (car found)))))))

;; A scroll to a row may stop part of a pixel past its edge.
(define (at-in-sight? v)
  (test-browser:wait-for-applied %page)
  (let ([view (%box (format "#view-~a" (views:id v)))] [row (%box (format "#view-~a .ui-tree-row[aria-current=true]" (views:id v)))])
    (and view row (>= (+ (rectangle-y row) 1) (rectangle-y view))
         (<= (+ (rectangle-y row) (rectangle-height row) -1) (+ (rectangle-y view) (rectangle-height view))))))
