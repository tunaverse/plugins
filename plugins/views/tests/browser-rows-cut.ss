(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (undo) (echo-area) (options) (views rows) (web-test relay) (views-test settled) (views-test box) (views-test reader)
        (views-test one-line))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define (short-lines from n)
  (apply string-append (map (lambda (i) (format "line ~a\n" (+ from i))) (iota n))))

;; Line 201 is too long to draw whole and is cut into pieces; line 402
;; is as long as a line drawn whole may be, less a little. Both lie far
;; from what a page at the buffer's start is drawn.
(define b
  (buffers:make (buffers:free-name "cut")
    (string-append (short-lines 1 200)
                   (views-test/one-line:text (+ wrap-whole-length 6000)) "\n"
                   (short-lines 202 200)
                   (views-test/one-line:text (- wrap-whole-length 100)) "\n"
                   (short-lines 403 40))))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define doc (buffers:document b))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (source) (views-test/reader:plain b))

(define (line-start n) (document:line-start doc n))

(define (points) (map views:cursor-point (views:cursors v)))

(define (text-now) (document:text (buffers:document b)))

(define (relay js) (evaluate (string-append "window.__relay." js)))

(define (held) (vector->list (relay "bodies()")))

(define (wait-held n) (test-runner:wait-until (lambda () (= n (length (held)))) held))

(define (posts) (evaluate "window.__relay.log.length"))

(define (answers-since from)
  (map (lambda (a) (field a "state"))
       (filter (lambda (item) (and item (field item "q")))
               (map (lambda (body) (field (string->json body) "report"))
                    (vector->list (evaluate (format "window.__relay.log.slice(~a)" from)))))))

(define (key! key code)
  (evaluate (format "document.body.dispatchEvent(new KeyboardEvent('keydown', { bubbles: true, key: '~a', code: '~a' }))" key code)))

;; Where the reader lands a cursor at POS so many rows on, toward GOAL
;; where a run of moves keeps one.
(define (read-move pos rows . goal)
  (let ([r (evaluate (views-test/reader:call "move" id (source) pos 1 (if (and (pair? goal) (car goal)) (car goal) 'null) rows))])
    (and (pair? r) (field r "pos"))))

(define (show! pos)
  (views:place! v pos (views:edge center))
  (test-browser:wait-for-applied page)
  (settle!))

(define (cursors! . positions)
  (relay "hold(null)")
  (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
  (views:set-point! v (car positions))
  (for-each (lambda (p) (views:add-cursor! v p)) (cdr positions))
  (test-browser:wait-for-applied page)
  (settle!))

(define (failure thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(define refused "a cursor out of view cannot move by rows through a line too long to draw whole")

(define near (+ (line-start 2) 3))
(define in-pieces (+ (line-start 201) 9000))
(define in-whole (+ (line-start 402) (quotient wrap-whole-length 2)))

(define (measured)
  (evaluate (format "[...document.getElementById('view-~a').children].filter((el) => el.slot === 'measure').length" id)))

(settle!)

(test "a cursor the view shows in a line cut into pieces moves by rows as the reader reads the view's own rows, down and up"
  (cursors! in-pieces)
  (show! in-pieces)
  (check (< 3 (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" id))))
  ;; A run of moves keeps its goal though the pieces the page holds
  ;; change under it and the line's rows break elsewhere.
  (for-each
    (lambda (key rows)
      (let ([want (read-move (views:point v) rows (views:cursor-goal-x (car (views:cursors v))))])
        (check (not (= want (views:point v))))
        (test-browser:press! page key)
        (settle!)
        (check-equal? want (views:point v))))
    '("<down>" "<down>" "<down>" "<up>" "<up>" "<up>" "<up>") '(1 1 1 -1 -1 -1 -1)))

(test "a cursor out of view in such a line refuses the move for every cursor, after one answer: none moves, no rows are drawn apart for it, and the message names the command"
  (cursors! near in-pieces)
  (show! near)
  (for-each
    (lambda (key command)
      (let ([from (posts)])
        (check-equal? (list (list command refused)) (failure (lambda () (test-browser:press! page key) (settle!))))
        (check-equal? (list near in-pieces) (points))
        (check-equal? '("unsupported") (answers-since from))
        (check-equal? 0 (measured))))
    '("<down>" "<up>") '(editing:next-line editing:previous-line)))

(test "what was typed behind a refused move is not run, and the message counts it"
  (cursors! near in-pieces)
  (show! near)
  (let ([before (text-now)])
    (relay "hold('\"q\":')")
    (let ([said (failure
                  (lambda ()
                    (key! "ArrowDown" "ArrowDown")
                    (wait-held 1)
                    (key! "x" "KeyX")
                    (test-runner:wait-for-batch)
                    (relay "hold(null)")
                    (relay "send(0)")
                    (test-browser:wait-for-applied page)
                    (settle!)))])
      (check-equal? (list (list 'editing:next-line (string-append refused ", so 1 input typed after it was not run"))) said)
      (check-equal? before (text-now))
      (check-equal? (list near in-pieces) (points)))))

(test "a far cursor in a short line is refused where its walk would enter such a line, from above it and from below, and moves where the walk stops short of it"
  (show! near)
  (for-each
    (lambda (line key command)
      (cursors! near (line-start line))
      (check-equal? (list (list command refused)) (failure (lambda () (test-browser:press! page key) (settle!))))
      (check-equal? (list near (line-start line)) (points)))
    '(200 202) '("<down>" "<up>") '(editing:next-line editing:previous-line))
  (for-each
    (lambda (line key to)
      (cursors! near (line-start line))
      (test-browser:press! page key)
      (settle!)
      (check-equal? (line-start to) (cadr (points))))
    '(199 203) '("<down>" "<up>") '(200 202)))

(test "a far cursor in a line drawn whole moves as the reader reads that line once the view shows it"
  (for-each
    (lambda (key rows)
      (cursors! near in-whole)
      (show! near)
      (test-browser:press! page key)
      (settle!)
      (let ([landed (cadr (points))])
        (check (not (= landed in-whole)))
        (cursors! in-whole)
        (show! in-whole)
        (check-equal? (read-move in-whole rows) landed)))
    '("<down>" "<up>") '(1 -1)))

(test "of a cursor in view, a far one in a line drawn whole and a far one in a line cut into pieces, none moves"
  (cursors! near in-whole in-pieces)
  (show! near)
  (check-equal? (list (list 'editing:next-line refused)) (failure (lambda () (test-browser:press! page "<down>") (settle!))))
  (check-equal? (list near in-whole in-pieces) (points)))

(test "the page reported no error"
  (cursors! near)
  (check-equal? '#() (evaluate "window.__errors")))
