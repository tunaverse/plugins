#!tuna
(import (tuna) (test) (test-browser) (cdp page) (design-tokens) (layout) (layout-split) (views) (buffers) (document) (haml) (tables))

(define page (test-browser:open (page-options [width 800] [height 600])))

(define quiet '())

(define (named name)
  (or (buffers:find name) (buffers:make name (string-append name "\n"))))

(define (hide-quiet draw part view client)
  (if (memq (views:buffer view) quiet) '() (draw part view client)))

(advice-add! layout:draw-view-atom hide-quiet)

(define (atom name) (views:view (list (cons 'view (views:id (views:make (named name)))) (cons 'buffer name))))

(define (part name) (layout:region '((size . content) (depth . 10) (locked . #t)) (atom name)))

(define (content-atom name)
  (views:view (list (cons 'view (views:id (views:make (named name)))) (cons 'buffer name) (cons 'size 'content))))

(define (show! root)
  (let ([n (document:length (buffers:document layout:buffer))])
    (buffers:replace! layout:buffer 1 (- n 1) (document:from-datum root))))

(define (hush! . names)
  (set! quiet (map named names))
  (test-browser:wait-for-applied page))

(define (boxes selector)
  (test-browser:call
    (lambda ()
      (map (lambda (e) (let ([r (element-box e)]) (list (rectangle-y r) (+ (rectangle-y r) (rectangle-height r)))))
           (page-query page selector)))))

(define (style selector property)
  (test-browser:call (lambda () (map (lambda (e) (element-style e property)) (page-query page selector)))))

(define children ".layout-screen > .layout-region > .split > .split-child:not(.split-child-empty)")

(define (gaps)
  (let loop ([bs (boxes children)] [acc '()])
    (if (or (null? bs) (null? (cdr bs)))
        (reverse acc)
        (loop (cdr bs) (cons (- (car (cadr bs)) (cadar bs)) acc)))))

(define (ends) (let ([bs (boxes children)]) (list (caar bs) (cadr (car (last-pair bs))))))

(show! (layout-split:container '((direction . column))
         (part "first") (layout:region '((other-view . #t)) (atom "middle")) (part "between") (layout:region '() (atom "low")) (part "last")))

(test "in a frame a content-sized child that draws nothing takes no gap, wherever it stands, and has it back when it draws"
  (hush!)
  (check-equal? '(4.0 4.0 4.0 4.0) (map inexact (gaps)))
  (for-each
    (lambda (name)
      (hush! name)
      (check-equal? '(4.0 4.0 4.0) (map inexact (gaps)))
      (check-equal? '(4.0 596.0) (map inexact (ends))))
    '("first" "between" "last"))
  (hush! "first" "between" "last")
  (check-equal? '(4.0) (map inexact (gaps)))
  (hush!)
  (check-equal? '(4.0 4.0 4.0 4.0) (map inexact (gaps))))

(test "the frame keeps its padding but on an edge where something is drawn beside the screen for the client"
  (tables:set! layout:below-screen 'strip (lambda (client) (haml (:div ([style "flex: none; block-size: 20px"])))))
  (test-browser:wait-for-applied page)
  (check-equal? '(4.0 580.0) (map inexact (ends)))
  (tables:set! layout:above-screen 'strip (lambda (client) (haml (:div ([style "flex: none; block-size: 20px"])))))
  (tables:set! layout:below-screen 'strip (lambda (client) #f))
  (test-browser:wait-for-applied page)
  (check-equal? '(20.0 596.0) (map inexact (ends)))
  (tables:remove! layout:above-screen 'strip)
  (tables:remove! layout:below-screen 'strip)
  (test-browser:wait-for-applied page)
  (check-equal? '(4.0 596.0) (map inexact (ends))))

(show! (layout-split:container '((direction . column)) (content-atom "first") (atom "middle") (content-atom "last")))

(test "in a split with rules the rule of a child that draws nothing goes with it, and the first child that draws has none"
  (hush!)
  (check-equal? '("0px" "1px" "1px") (style children "border-top-width"))
  (hush! "first")
  (check-equal? '("0px" "1px") (style children "border-top-width"))
  (hush! "last")
  (check-equal? '("0px" "1px") (style children "border-top-width"))
  (hush!)
  (check-equal? '("0px" "1px" "1px") (style children "border-top-width")))
