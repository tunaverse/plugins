(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (buffers) (document) (editing) (echo-area)
        (status-line) (minibuffer) (options))

(define options (page-options [width 1200] [height 900] [color-scheme (color-scheme light)]))

(define first-page (test-browser:open options))

(define b (buffers:make (buffers:free-name "long") (apply string-append (map (lambda (i) (format "line ~a\n" (+ i 1))) (iota 300)))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (line-of p) (document:line (buffers:document b) p))

(define (px text) (string->number (substring text 0 (- (string-length text) 2))))

(define (point-row page)
  (test-browser:call
    (lambda ()
      (let* ([view (car (page-query page (format "#view-~a" (views:id v))))]
             [cursor (car (page-query page (format "#view-~a .primary" (views:id v))))]
             [line (px (element-style view "--views-line-height"))]
             [top (+ (rectangle-y (element-box view)) (px (element-style view "padding-top")))])
        (exact (round (/ (- (rectangle-y (element-box cursor)) top) line)))))))

(test "the leading page reports as following point scrolls it, so what Tuna knows it shows holds point, as flash and show-paren read it"
  (for-each (lambda (i) (test-browser:press! first-page "C-n")) (iota 60))
  (test-runner:wait-until
    (lambda ()
      (let ([p (views:point v)])
        (exists (lambda (r) (<= (car r) p (cdr r))) (views:shown-ranges v (test-browser:client first-page)))))))

(test "a page opened after following point scrolled the view shows the top line the first page shows, as a reload does"
  (test-runner:wait-until
    (lambda () (= (line-of (views:top v #f)) (line-of (views:top v (test-browser:client first-page))))))
  (let ([row (point-row first-page)] [second-page (test-browser:open options)])
    (check (> row 20))
    (check-equal? row (point-row second-page))))

(test "where cursors are not drawn, following point brings the block holding it into view"
  (let ([quiet (buffers:make (buffers:free-name "quiet") (apply string-append (map (lambda (i) (format "row ~a\n" (+ i 1))) (iota 300))))])
    (buffers:with-buffer quiet (options:set-local! views:cursor-visible #f))
    (layout:switch-to-buffer quiet)
    (test-browser:wait-for-applied first-page)
    (test-browser:press! first-page "M->")
    (let ([id (views:id (layout:selected-view))])
      (define (point-block-shown?)
        (let* ([view (car (page-query first-page (format "#view-~a" id)))]
               [block (element-attribute view "data-point-block")]
               [rows (and block (page-query first-page (format "#view-~a .line[data-block=\"~a\"]" id block)))])
          (and (pair? rows)
               (let ([r (element-box (car rows))] [w (element-box view)])
                 (and (>= (rectangle-y r) (rectangle-y w))
                      (<= (+ (rectangle-y r) (rectangle-height r)) (+ (rectangle-y w) (rectangle-height w))))))))
      (test-runner:wait-until (lambda () (test-browser:call point-block-shown?))))))
