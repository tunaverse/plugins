#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (views) (buffers) (options) (status-line))

(define page (test-browser:open (page-options [width 900] [height 500])))
(define v (layout:selected-view))

(define (show! moves?)
  (let ([b (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 400))))])
    (buffers:with-buffer b (options:set-local! views:hand-scroll-moves-point moves?))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)))

(define (percent) (status-line:show-percent-position v))
(define (shown) (test-browser:call (lambda () (element-text (car (page-query page ".layout-view.selected > .status-line [data-segment='status-line:percent-position']"))))))
(define (wheel! by)
  (test-browser:call (lambda () (page-wheel! page (make-point 300 200) 0 by))))
(define (number s) (string->number (substring s 0 (- (string-length s) 1))))

(test "where a scroll by hand leaves point where it is, the percentage tells where the window is, to the end and back"
  (show! #f)
  (check-equal? "Top" (percent))
  (wheel! 3000)
  (test-runner:wait-until (lambda () (not (equal? "Top" (percent)))))
  (check (< 20 (number (percent)) 60))
  (test-runner:wait-until (lambda () (equal? (percent) (shown))))
  (check-equal? 1 (views:point v))
  (wheel! 90000)
  (test-runner:wait-for-value "Bot" percent)
  (test-runner:wait-for-value "Bot" shown)
  (wheel! -90000)
  (test-runner:wait-for-value "Top" shown))

(test "a command that moves point takes the window along, and the percentage with it"
  (show! #f)
  (wheel! 90000)
  (test-runner:wait-for-value "Bot" percent)
  (views:set-point! v 20)
  (test-runner:wait-for-value "Top" percent)
  (test-runner:wait-for-value "Top" shown))

(test "what is all in view is All, and what does not hold all there is says nothing"
  (let ([b (buffers:make "short" "a\nb\nc\n")])
    (buffers:with-buffer b (options:set-local! views:hand-scroll-moves-point #f))
    (layout:switch-to-buffer b)
    (views:set-point! v 5)
    (test-runner:wait-for-value "All" percent)
    (buffers:with-buffer b (options:set-local! views:holds-all? #f))
    (check-equal? #f (percent))))

(test "where such a scroll takes point along, the percentage is point's"
  (show! #t)
  (wheel! 3000)
  (test-runner:wait-until (lambda () (> (views:point v) 1)))
  (test-runner:wait-until (lambda () (equal? (percent) (shown))))
  (check (< 20 (number (percent)) 60)))

(test "views:region-description describes the region, or leaves it to its characters and lines"
  (let ([b (buffers:make "cells" "a b\nc d\n")])
    (layout:switch-to-buffer b)
    (views:set-point! v 1)
    (views:set-mark! v 7)
    (check-equal? "6 characters, 2 lines" (status-line:show-region-size v))
    (buffers:with-buffer b (options:set-local! views:region-description (lambda (view) (and (eq? view v) "2 × 2 cells"))))
    (check-equal? "2 × 2 cells" (status-line:show-region-size v))
    (buffers:with-buffer b (options:set-local! views:region-description (lambda (view) #f)))
    (check-equal? "6 characters, 2 lines" (status-line:show-region-size v))))
