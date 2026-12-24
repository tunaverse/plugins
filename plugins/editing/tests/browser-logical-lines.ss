#!tuna
(import (tuna) (test) (test-browser) (cdp page) (haml) (views) (layout) (buffers) (document) (options) (keys) (tables) (web) (editing)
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

(buffers:define-kind flexed (inline) (draw (lambda (node view) (haml (:span ([style "flex: none; inline-size: 9em; overflow: hidden"]) (views:draw-children view node))))))
(buffers:define-kind flex-row (whole) (draw (lambda (node view) (haml (:div.flexed-row (views:draw-children view node))))))
(call-with-output-file (string-append (getenv "HOME") "/.config/tuna/flexed.css")
  (lambda (p) (put-string p ".flexed-row > .line { display: flex; }\n")) 'replace)
(tables:set! web:stylesheets 'flexed "flexed.css")

(test "and where a row's line is laid out as a flex box, its parts side by side"
  (let ([b (buffers:make "*flexed*"
             (apply rows '() (map (lambda (i) (flex-row '() (flexed '() (format "Sender ~a" (expt 10 i))) (part '() (format "What it is about ~a" i)) "\n")) (iota 8))))])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (check! b 3 moves)
    (check! b 25 '("<down>" "<right>" "<left>" "<end>" "<home>" "<up>"))))

(test "and through lines long enough to be drawn in pieces, as moves by characters and to a line's start do there"
  (let* ([long (lambda (n) (apply string-append (map (lambda (i) (format "word~a " i)) (iota n))))]
         [b (buffers:make "*pieces*" (string-append "one\n" (long 90) "\n" (long 110) "\nlast one\n"))]
         [far (buffers:make "*far*" (string-append "one\n" (long 2000) "\nlast one\n"))])
    (for-each (lambda (b) (buffers:with-buffer b (options:set-local! views:wrap-lines #f))) (list b far))
    (check! b 3 '("<down>" "<right>" "<right>" "<left>" "<down>" "<down>" "<up>" "<up>" "<up>"))
    (check! b 516 '("<left>" "<right>" "<right>" "<right>" "<left>" "<home>" "<right>"))
    (check! far 20 '("<right>" "<right>" "<left>" "<home>" "<up>" "<down>"))))

(test "End waits where the page holds no end of the line, wrapped or not"
  (let ([b (buffers:make "*no-end*" (string-append "one\n" (apply string-append (map (lambda (i) (format "word~a " i)) (iota 3000))) "\nlast\n"))])
    (for-each
      (lambda (wrap?)
        (buffers:with-buffer b (options:set-local! views:wrap-lines wrap?))
        (show! b 20)
        (views-test/previews:delay! page 800)
        (check-equal? 'null (vector-ref (views-test/settled:evaluate page (format "window.__cursorsAfter(~a, [['End', false]])" (views:id v))) 1))
        (views-test/previews:wait-for-inputs! page v)
        (views-test/previews:delay! page 0)
        (check-equal? (- (document:length (buffers:document b)) 7) (views:point v)))
      '(#t #f))))

(test "Down past the last line goes to the end of the text and Up past the first to its start, at once, and keep the column"
  (let ([b (buffers:make "*short*" "first line\nsecond")])
    (buffers:with-buffer b (options:set-local! views:wrap-lines #f))
    (check! b 4 '("<down>" "<down>" "<up>" "<up>" "<down>"))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
