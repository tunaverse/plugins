#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (layout) (buffers) (document) (options) (commands)
        (editing) (echo-area) (status-line) (minibuffer) (views-test box))

(define page (test-browser:open (page-options [width 1200] [height 900] [color-scheme (color-scheme light)])))

(views-test/box:install! page)

(define b (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (px text) (string->number (substring text 0 (- (string-length text) 2))))

(define (view-element) (car (page-query page (format "#view-~a" (views:id v)))))

;; The view keeps a gutter for its scroll bar, which the text never
;; reaches.
(define (client-right)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" (format "(() => { const v = document.getElementById('view-~a'); return v.getBoundingClientRect().left + scrollBox(v).clientLeft + scrollBox(v).clientWidth; })()" (views:id v)))
                            (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define (view-number expression)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate"
                      (list (cons "expression" (format "(() => { const view = document.getElementById('view-~a'); return ~a; })()" (views:id v) expression))
                            (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define (scroll-left) (view-number "scrollBox(view).scrollLeft"))

;; The padding beside the text is the scrolling box's.
(define (padding side)
  (view-number (format "parseFloat(getComputedStyle(scrollBox(view)).padding~a)" side)))

(define (text-left)
  (+ (test-browser:call (lambda () (rectangle-x (element-box (view-element))))) (padding "Left")))

(define (cursor-box) (views-test/box:caret page (views:id v)))

(define (rows-above-point)
  (test-browser:call
    (lambda ()
      (let* ([view (view-element)]
             [top (+ (rectangle-y (element-box view)) (px (element-style view "padding-top")))])
        (/ (- (rectangle-y (cursor-box)) top) (px (element-style view "--views-line-height")))))))

(define (row-of-point) (exact (round (rows-above-point))))

;; A scroll command asks the page and waits for its answer, which the
;; key's request does not.
(define (scroll! keys command)
  (test-browser:press! page keys)
  (test-runner:wait-until (lambda () (eq? command (commands:last-command))))
  (test-browser:wait-for-applied page))

(define (column-start line) (+ (document:line-start (buffers:document b) line) 3))

(test "with views:page-scroll-keeps-row off, point that C-v leaves above the view goes to the first whole row"
  (views:set-point! v (column-start 10))
  (test-browser:wait-for-applied page)
  (scroll! "C-v" views:scroll-up)
  ;; A view whose height is no count of rows is scrolled to within a row.
  (check (<= 0 (rows-above-point)))
  (check (< (rows-above-point) 1))
  (test-browser:press! page "M-<")
  (test-browser:wait-for-applied page))

(test "with views:page-scroll-keeps-row on, C-v keeps point on its row and column, and M-v after it brings point back"
  (options:set! views:page-scroll-keeps-row #t)
  (views:set-point! v (column-start 10))
  (test-browser:wait-for-applied page)
  (let ([row (row-of-point)] [p (views:point v)])
    (scroll! "C-v" views:scroll-up)
    (check-equal? row (row-of-point))
    (check (> (views:point v) p))
    (check-equal? 3 (- (views:point v) (document:line-start (buffers:document b) (document:line (buffers:document b) (views:point v)))))
    (scroll! "M-v" views:scroll-down)
    (check-equal? p (views:point v)))
  (options:set! views:page-scroll-keeps-row #f))

(define wide (buffers:make (buffers:free-name "wide") (string-append (make-string 400 #\x) "\n")))

(test "where lines do not wrap, point followed sideways keeps views:sideways-margin columns from the right edge, and from the left edge once the view has scrolled"
  (buffers:with-buffer wide (options:set-local! views:wrap-lines #f))
  (layout:switch-to-buffer wide)
  (for-each
    (lambda (margin)
      (options:set! views:sideways-margin margin)
      (views:set-point! v 0)
      (test-browser:wait-for-applied page)
      (views:set-point! v 200)
      (test-browser:wait-for-applied page)
      (let ([at-200 (test-browser:call cursor-box)])
        (views:set-point! v 195)
        (test-browser:wait-for-applied page)
        (let* ([column (/ (- (rectangle-x at-200) (rectangle-x (test-browser:call cursor-box))) 5)]
               [right (- (client-right) (padding "Right"))]
               [gap (- right (+ (rectangle-x at-200) (rectangle-width at-200)))])
          (check (< (abs (- gap (* margin column))) 2))
          ;; Column 30 shows with the view at offset 0, so the view goes
          ;; back there rather than by the least move.
          (views:set-point! v 30)
          (test-browser:wait-for-applied page)
          (check-equal? 0 (scroll-left))
          (let ([cursor (test-browser:call cursor-box)])
            (check (<= (text-left) (rectangle-x cursor) (+ (rectangle-x cursor) (rectangle-width cursor)) right)))
          ;; A column left of the view that offset 0 would not show comes
          ;; in by the least move, the margin from the left edge.
          (views:set-point! v 399)
          (test-browser:wait-for-applied page)
          (let-values ([(columns rows) (views:body-size v (test-browser:client page))])
            (views:set-point! v (+ columns margin 5)))
          (test-browser:wait-for-applied page)
          ;; The page moves to the cursor in the frame after the screen.
          (test-runner:wait-until (lambda () (>= (rectangle-x (test-browser:call cursor-box)) (text-left))))
          (check (> (scroll-left) 0))
          (check (< (abs (- (- (rectangle-x (test-browser:call cursor-box)) (text-left)) (* margin column))) 2)))))
    '(0 5 12))
  (check-raises message-condition? (options:set! views:sideways-margin -1)))
