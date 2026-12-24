#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (buffers) (document) (editing) (echo-area)
        (status-line) (minibuffer) (options) (design-tokens) (views-test box))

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
             [cursor (views-test/box:caret page (views:id v))]
             [line (px (element-style view "--views-line-height"))]
             [top (+ (rectangle-y (element-box view)) (px (element-style view "padding-top")))])
        (exact (round (/ (- (rectangle-y cursor) top) line)))))))

(define (string-index s c)
  (let loop ([i 0]) (cond [(= i (string-length s)) #f] [(char=? (string-ref s i) c) i] [else (loop (+ i 1))])))

(define (string-after s prefix)
  (let loop ([i 0])
    (cond
      [(> (+ i (string-length prefix)) (string-length s)) #f]
      [(string=? prefix (substring s i (+ i (string-length prefix)))) (substring s (+ i (string-length prefix)) (string-length s))]
      [else (loop (+ i 1))])))

(define (shows-point? page)
  (let ([e (views:edges v (test-browser:client page))] [doc (buffers:document b)])
    (and (views:edges-first e)
         (<= (views:edges-first e) (document:line-start doc (line-of (views:point v))) (views:edges-last e)))))

(test "the page reports as following point scrolls it, so what Tuna knows it shows holds point, as show-paren reads it"
  (for-each (lambda (i) (test-browser:press! first-page "C-n")) (iota 60))
  (test-runner:wait-until (lambda () (shows-point? first-page))))

(test "a page opened after following point scrolled the view shows point on the row the first page shows it, as a reload does"
  (test-runner:wait-until (lambda () (shows-point? first-page)))
  (let ([row (point-row first-page)] [second-page (test-browser:open options)])
    (check (> row 20))
    (check-equal? row (point-row second-page))))

(test "where cursors are not drawn, following point brings the block holding it into view"
  (let ([quiet (buffers:make (buffers:free-name "quiet") (apply string-append (map (lambda (i) (format "row ~a\n" (+ i 1))) (iota 300))))])
    (buffers:with-buffer quiet (options:set-local! views:cursor-visible #f))
    (layout:switch-to-buffer quiet)
    (test-browser:wait-for-applied first-page)
    (test-browser:press! first-page "M->")
    (let* ([quiet-view (layout:selected-view)] [id (views:id quiet-view)]
           [doc (buffers:document quiet)]
           [point-line (document:line doc (views:point quiet-view))])
      ;; With no cursor drawn the view keeps the row that holds point.
      (define (point-row-shown?)
        (let* ([view (car (page-query first-page (format "#view-~a" id)))]
               [scroller (car (page-query first-page (format "#view-~a" id)))]
               [keep (element-attribute scroller "keep")]
               [to (and keep (string-after keep "\"to\":\""))]
               [row (and to (page-query first-page (string-append "#" (substring to 0 (string-index to #\")))))])
          (and (pair? row)
               (equal? point-line
                       (let ([mark (element-attribute (car row) "data-tuna-at")])
                         (document:line doc (string->number (substring mark 1 (string-length mark))))))
               (let ([r (element-box (car row))] [w (element-box view)])
                 (and (>= (rectangle-y r) (rectangle-y w))
                      (<= (+ (rectangle-y r) (rectangle-height r)) (+ (rectangle-y w) (rectangle-height w))))))))
      (test-runner:wait-until (lambda () (test-browser:call point-row-shown?))))))

;; A paragraph is one row however many lines it wraps into, so only the
;; cursor's element says which of them to lay at the edge. A view scrolls
;; no further than its content ends, so the lines after the paragraph give
;; the cursor's line room to reach the edge whatever the text size.
(test "a place at the top edge on the cursor in a wrapped paragraph lays the top of the cursor's line of it on the edge"
  (let* ([words (apply string-append (map (lambda (i) (vector-ref '#("alpha " "be " "gamma " "delta ") (mod (* i 7919) 4))) (iota 1500)))]
         [para (buffers:make (buffers:free-name "paragraph") (string-append "before\n" words "\n" (apply string-append (make-list 60 "after\n"))))])
    (layout:switch-to-buffer para)
    (test-browser:wait-for-applied first-page)
    (let ([v (layout:selected-view)] [at (+ 7 (quotient (string-length words) 2))])
      (views:set-point! v at)
      (views:place! v at (views:edge start))
      (test-browser:wait-for-applied first-page)
      (test-runner:wait-until
        (lambda ()
          (test-browser:call
            (lambda ()
              (let* ([view (car (page-query first-page (format "#view-~a" (views:id v))))]
                     [cursor (views-test/box:caret first-page (views:id v))]
                     [line (px (element-style view "--views-line-height"))]
                     [top (+ (rectangle-y (element-box view)) (px (element-style view "padding-top")))]
                     [line-top (- (+ (rectangle-y cursor) (/ (rectangle-height cursor) 2)) (/ line 2))])
                (< (abs (- line-top top)) 1)))))))))
