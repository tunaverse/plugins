#!tuna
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

;; The rows of text the cut line lays out, counted from the boxes of
;; its text once the page holds every piece of it from the first.
(define (cut-line-rows)
  (show! (+ (line-start 201) (quotient (+ wrap-whole-length 6000) 2)))
  (check-equal? (quotient (+ wrap-whole-length 6000 wrap-piece-length) wrap-piece-length)
                (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" id)))
  (evaluate (format (string-append
                      "(() => { const row = document.querySelector('#view-~a [data-tuna-piece]').closest('[data-tuna-row]');"
                      " const range = document.createRange(); range.selectNodeContents(row);"
                      " return new Set([...range.getClientRects()].filter((r) => r.width > 0).map((r) => Math.round(r.top))).size; })()")
                    id)))

;; Fifty rows down from line 150 is line 200, the next row the cut
;; line's first, and the row after its last is line 202.
(test "a cursor in view moves by rows through the whole of such a line, of which the page held the start at most, in one answer: it lands as many rows on as the line's rows of text leave, and the same move up brings it back"
  (cursors! (line-start 150))
  (show! (line-start 150))
  (check (> 10 (evaluate (format "document.querySelectorAll('#view-~a [data-tuna-piece]').length" id))))
  (let ([from (posts)])
    (test-browser:press! page "C-u 3 0 0 <down>")
    (settle!)
    (check-equal? '("ok") (answers-since from)))
  (let ([landed (views:point v)])
    (test-browser:press! page "C-u 3 0 0 <up>")
    (settle!)
    (check-equal? (line-start 150) (views:point v))
    (let ([rows (cut-line-rows)])
      (check (< 50 rows 249))
      (check-equal? (line-start (+ 202 (- 300 51 rows))) landed))))

(test "with a far cursor whose rows drawn apart hold the row of a cursor in view, the one in view lands in such a line where it lands alone, and the far one as many lines on, in one answer"
  (cursors! (line-start 175))
  (show! (line-start 185))
  (test-browser:press! page "C-u 1 2 0 <down>")
  (settle!)
  (let ([alone (views:point v)])
    (check (< (line-start 201) alone (line-start 202)))
    (cursors! (line-start 175) (line-start 60))
    (show! (line-start 185))
    (let ([from (posts)])
      (test-browser:press! page "C-u 1 2 0 <down>")
      (settle!)
      (check-equal? '("ok") (answers-since from))
      (check-equal? (list alone (line-start 180)) (points)))))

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

(define (starts-with? text prefix)
  (and (>= (string-length text) (string-length prefix)) (string=? prefix (substring text 0 (string-length prefix)))))

(define (ends-with? text suffix)
  (let ([n (string-length text)] [k (string-length suffix)])
    (and (>= n k) (string=? suffix (substring text (- n k) n)))))

;; A row of the view here is a piece of 512 positions and several rows
;; of text. The rows of the view a move of 400 is first guessed to walk
;; hold more positions than one move may add to a screen, and half of
;; them hold the move; 3,000 rows of text hold more themselves.
(test "a move by rows in such a line lands where fewer rows of the view than its count hold it, and one whose rows of text hold more than a move may add fails, names how much, and moves nothing"
  (let ([long (buffers:make (buffers:free-name "long cut") (string-append (views-test/one-line:text 750000) "\nlast\n"))])
    (layout:switch-to-buffer long)
    (test-browser:wait-for-applied page)
    (settle!)
    (check-equal? 1 (views:point v))
    (let ([want (evaluate (views-test/reader:call "move" id (views-test/reader:plain long) 1 1 'null 20))])
      (test-browser:press! page "C-u 2 0 <down>")
      (settle!)
      (check-equal? (field want "pos") (views:point v))
      (test-browser:press! page "C-u 3 8 0 <down>")
      (settle!)
      (test-browser:press! page "C-u 4 0 0 <up>")
      (settle!)
      (check-equal? 1 (views:point v)))
    (let ([said (failure (lambda () (test-browser:press! page "C-u 3 0 0 0 <down>") (settle!)))])
      (check-equal? '(editing:next-line) (map car said))
      (check (and (pair? said)
                  (starts-with? (cadar said) "cannot lay out ")
                  (ends-with? (cadar said) " characters for one move")))
      (check-equal? 1 (views:point v)))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (settle!)
    (buffers:kill! long)))

;; Each line is a row of the view and some fifty rows of text, so the
;; rows of the view first guessed for a move hold many times the move.
(test "a move by as many rows as two lines drawn whole hold lands at the start of the line two on, in a buffer of such lines"
  (let ([whole (buffers:make (buffers:free-name "whole lines")
                 (apply string-append (map (lambda (i) (string-append (views-test/one-line:text (- wrap-whole-length 100)) "\n")) (iota 100))))])
    (layout:switch-to-buffer whole)
    (test-browser:wait-for-applied page)
    (settle!)
    (let ([rows (evaluate (format (string-append
                                    "(() => { const range = document.createRange(); range.selectNodeContents(document.querySelector('#view-~a .line'));"
                                    " return new Set([...range.getClientRects()].filter((r) => r.width > 0).map((r) => Math.round(r.top))).size; })()")
                                  id))])
      (check (< 20 rows 200))
      (check-equal? 1 (views:point v))
      (test-browser:press! page
        (format "C-u ~{~a ~}<down>" (map (lambda (c) (string c)) (string->list (number->string (* 2 rows))))))
      (settle!)
      (check-equal? (document:line-start (buffers:document whole) 3) (views:point v)))
    (layout:switch-to-buffer b)
    (test-browser:wait-for-applied page)
    (settle!)
    (buffers:kill! whole)))

(test "the page reported no error"
  (cursors! near)
  (check-equal? '#() (evaluate "window.__errors")))
