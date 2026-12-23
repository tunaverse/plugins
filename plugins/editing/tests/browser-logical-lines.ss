(import (tuna) (test) (test-browser) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (keys) (tables) (editing)
        (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 600] [height 500]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define v (layout:selected-view))

(define (show! b p)
  (layout:switch-to-buffer b)
  (views:set-mark! v #f)
  (views:set-point! v p)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id v)))

(define (check! b p keys) (views-test/previews:check-cursors! page v (lambda () (show! b p)) keys))

(keys:remap! keys:global editing:next-line editing:next-logical-line)
(keys:remap! keys:global editing:previous-line editing:previous-logical-line)

(define moves '("<down>" "<down>" "<down>" "<up>" "<right>" "<up>" "<up>" "<down>"))

(test "editing:next-logical-line and previous-logical-line show at once in the column they go to, past the rows a long line takes and a tab"
  (let ([text (string-append "a short line\n" (apply string-append (map (lambda (i) (format "word~a " i)) (iota 60))) "\n\ttabbed line\n\nlast line of all\n")])
    (define wrapped (buffers:make "*wrapped*" text))
    (buffers:with-buffer wrapped (options:set-local! views:wrap-lines #t))
    (check! wrapped 9 moves)
    (check! wrapped 120 moves)
    (check! wrapped 3 '("S-<down>" "S-<down>" "<down>"))))

(buffers:define-kind rows (content nodes))
(buffers:define-kind part (inline))
(buffers:define-kind row (whole) (draw (lambda (node view) (haml (:div (:span "*") (views:draw-children view node) (:span "9 May"))))))

(test "and from row to row of nodes that hold a line of parts each, as a list of messages is drawn"
  (let ([b (buffers:make "*rows*"
             (apply rows '() (map (lambda (i) (row '() (part '() (format "Sender ~a" (expt 10 i))) (part '() (format "What it is about ~a" i)) "\n")) (iota 8))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (check! b 3 moves)
    (check! b 25 moves)))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
