#!tuna
(import (tuna) (test) (test-browser) (test-runner) (cdp page) (design-tokens) (sidebar) (layout)
        (buffers) (document) (views) (timers) (sidebar-test panels))

(views:set-buffer! (layout:selected-view) (buffers:make "*scratch*" "text\n"))

(define files sidebar-test/panels:files)
(define outline sidebar-test/panels:outline)
(define view sidebar-test/panels:view)

(sidebar:add! "Explorer" 'files files outline)
(timers:sleep 0)

(define page (test-browser:open (page-options [width 1200] [height 800] [color-scheme (color-scheme light)])))

(define (query selector) (test-browser:call (lambda () (page-query page selector))))

(define (box e) (test-browser:call (lambda () (element-box e))))

(define (header title)
  (find (lambda (e) (equal? title (test-browser:call (lambda () (element-text e))))) (query ".split-header-title")))

(define (part b)
  (car (query (format ".split-child:has(> .layout-view[data-at=\"~a\"])" (document:node-start (layout:view-node (view b)))))))

(define (height b) (rectangle-height (box (part b))))

(define (panel) (box (car (query ".tabs-panel"))))

;; A part after the first has a rule along its edge.
(define (near? a b) (< (abs (- a b)) 1.5))

(define (click! e) (test-browser:click! page e) (test-browser:wait-for-applied page))

(define (centre e)
  (let ([r (box e)]) (make-point (+ (rectangle-x r) (/ (rectangle-width r) 2)) (+ (rectangle-y r) (/ (rectangle-height r) 2)))))

(define (divider) (car (query ".split.headers > .split-child > .split-divider")))

(test "two views share the panel two to one; a drag of the divider between them moves the lower one's header with it, and a double click shares the panel equally"
  (click! (car (query ".layout-tabs-label")))
  (check-compare near? (/ (height (files)) 2) (height (outline)))
  (let ([was (height (files))] [top (rectangle-y (box (header "Symbols")))] [at (centre (divider))])
    (test-browser:drag! page (divider) (make-point (point-x at) (+ (point-y at) 100)))
    (test-browser:wait-for-applied page)
    (check-compare near? (+ was 100) (height (files)))
    (check-compare near? (+ top 100) (rectangle-y (box (header "Symbols"))))
    (test-browser:double-click! page (divider))
    (test-browser:wait-for-applied page)
    (check-compare near? (height (files)) (height (outline)))))

(test "a click on a header gives its view's room to the other; with both collapsed the headers stack at the top and the panel keeps its size"
  (let ([size (panel)] [header-height (rectangle-height (box (car (query ".split-header"))))])
    (click! (header "Files"))
    (check-compare near? (- (rectangle-height size) header-height) (height (outline)))
    (click! (header "Symbols"))
    (check-equal? '() (query ".headers .layout-view"))
    (check-compare near? (rectangle-width size) (rectangle-width (panel)))
    (check-compare near? (rectangle-height size) (rectangle-height (panel)))
    (let ([tops (map (lambda (e) (rectangle-y (box e))) (query ".split-header"))])
      (check-compare near? (rectangle-y (panel)) (car tops))
      (check-compare near? (+ (car tops) header-height) (cadr tops)))
    (click! (header "Files"))
    (check-compare near? (- (rectangle-height size) header-height) (height (files)))))
