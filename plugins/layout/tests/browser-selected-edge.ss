#!tuna
(import (tuna) (test) (test-browser) (cdp page) (design-tokens) (options) (buffers) (views) (layout) (commands) (keys)
        (views-test box) (views-test settled) (views-test pixels))

(define page (test-browser:open (page-options [width 800] [height 500] [color-scheme (color-scheme light)])))

(define b (buffers:make (buffers:free-name "edges") "one\ntwo\n"))

;; Where lines do not wrap, a view paints a strip beside its text.
(buffers:with-buffer b (options:set-local! views:wrap-lines #f))
(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(test-browser:wait-for-applied page)
(views-test/settled:evaluate page views-test/settled:install-js)
(settle!)

(define (along selector side deep)
  (let* ([r (test-browser:call (lambda () (element-box (car (page-query page selector)))))]
         [left (rectangle-x r)] [top (rectangle-y r)] [right (+ left (rectangle-width r))] [bottom (+ top (rectangle-height r))])
    (views-test/pixels:take! page)
    (case side
      [(left) (views-test/pixels:colours page left top (+ left deep) bottom)]
      [(bottom) (views-test/pixels:colours page left (- bottom deep) right bottom)])))

(define ground (car (along ".layout-view.selected" 'left 1)))

;; The browser dithers a line's colour by a shade.
(define (whole? line)
  (and (for-all (lambda (c) (views-test/pixels:near? (car line) c)) line) (not (views-test/pixels:near? ground (car line)))))

(test "the line under a selected view with nothing below it runs from one edge of the view to the other"
  (let ([line (along ".layout-view.selected" 'bottom 2)])
    (check (whole? line))))

(test "under forced colours the outline of a selected view is whole beside its text"
  (views-test/pixels:emulate! page 'light #t)
  (settle!)
  (let ([line (along ".layout-view.selected" 'left 2)])
    (check (whole? line)))
  (views-test/pixels:emulate! page 'light #f))

(test "in part mode the outline of the selected part is whole beside its text"
  (commands:run layout:part-mode)
  (settle!)
  (let ([line (along ".part-selected" 'left 3)])
    (check (whole? line)))
  (commands:run layout:part-mode-leave))
