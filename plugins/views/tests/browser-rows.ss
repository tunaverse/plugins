#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (web) (views) (layout) (buffers) (document)
        (editing) (undo) (echo-area) (options) (web-test relay) (views-test settled) (views-test box) (views-test reader) (views-test prose))

(define early
  (string-append web-test/relay:script
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 700] [height 600]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (buffers:make (buffers:free-name "prose") (views-test/prose:text 400)))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define id (views:id v))

(define doc (buffers:document b))

(define (settle!) (views-test/settled:settle! page id))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (cursor) (car (views:cursors v)))

(define (source) (views-test/reader:plain b))

;; Where the reader lands a cursor, as a list of its position, its side
;; and the goal it kept, with how many rows it went.
(define (read-move pos side goal rows)
  (let ([r (evaluate (views-test/reader:call "move" id (source) pos side (or goal 'null) rows))])
    (and (pair? r) (list (field r "pos") (field r "side") (field r "x") (field r "went")))))

(define (place) (list (views:point v) (views:cursor-side (cursor))))

(define (near? a b) (< (abs (- a b)) 0.02))

(define (line-start n) (document:line-start doc n))

;; Where a move by the buffer's lines would put a cursor: the same
;; column of the line so many lines on.
(define (by-lines pos n)
  (let* ([line (document:line doc pos)] [column (- pos (line-start line))] [to (+ line n)])
    (min (+ (line-start to) column) (- (line-start (+ to 1)) 1))))

;; Whether the caret the page paints for the primary cursor stands where
;; the reader finds the cursor's position on its side: at that edge, and
;; on that row.
(define (caret-agrees?)
  (let ([painted (test-browser:call (lambda () (views-test/box:caret page id)))]
        [want (evaluate (views-test/reader:call "caret" id (source) (views:point v) (views:cursor-side (cursor))))])
    (and painted (pair? want)
         (< (abs (- (rectangle-x painted) (field want "x"))) 2.5)
         (< (field want "top") (+ (rectangle-y painted) (/ (rectangle-height painted) 2)) (field want "bottom")))))

(define differed 0)

;; One key that moves by rows, pressed where the reader has read the
;; layout: the cursor must land where the reader lands it, keep the goal
;; the reader kept, and show its caret there. DIFFERED counts the moves
;; that a move by the buffer's lines would have ended elsewhere.
(define (check-move! key rows goal)
  (let* ([from (place)] [want (read-move (car from) (cadr from) goal rows)])
    (unless (= (car want) (by-lines (car from) rows)) (set! differed (+ differed 1)))
    (test-browser:press! page key)
    (settle!)
    (check-equal? (list (car want) (cadr want)) (place))
    (check (near? (caddr want) (views:cursor-goal-x (cursor))))
    (check (caret-agrees?))
    want))

(define (go! pos)
  (views:set-point! v pos)
  (test-browser:wait-for-applied page)
  (settle!)
  (set! differed 0))

(settle!)

(test "Down and Up inside a wrapped line land on the row below and above, nearest where the cursor was across the row, where a move by lines would leave the line"
  (go! (+ (line-start 2) 30))
  (let ([first (check-move! "<down>" 1 #f)])
    (check-equal? 2 (document:line doc (views:point v)))
    (check-move! "<down>" 1 (caddr first))
    (check-move! "<up>" -1 (caddr first))
    (check-move! "<up>" -1 (caddr first))
    (check-equal? (list (+ (line-start 2) 30) 4) (list (views:point v) differed))))

(test "Down across lines goes to the first row of the next line, and the goal is kept through a short row and an empty one"
  (go! (+ (line-start 7) 60))
  (let* ([first (check-move! "C-n" 1 #f)] [goal (caddr first)])
    (let loop ([k 0])
      (when (< k 12)
        (check-move! "C-n" 1 goal)
        (loop (+ k 1))))
    (check (> (document:line doc (views:point v)) 9))
    (check (> differed 6))
    (check (near? goal (views:cursor-goal-x (cursor))))))

(test "a count moves that many rows at once, down and up"
  (go! (+ (line-start 2) 12))
  (let ([first (check-move! "C-u 5 C-n" 5 #f)])
    (check-equal? 5 (cadddr first))
    (check-move! "C-u 3 C-p" -3 (caddr first))
    (check-equal? 2 differed)))

(define (caret-top pos side)
  (field (evaluate (views-test/reader:call "caret" id (source) pos side)) "top"))

(test "a row that ends where its line wraps holds the cursor on the upstream side: its caret is painted at that row's end, the same position on the other side shows a row lower, and Down from each side lands a row apart"
  (go! (- (line-start 6) 1))
  (let* ([up (check-move! "<up>" -1 #f)] [p (car up)])
    (check-equal? -1 (cadr up))
    (check (< (caret-top p -1) (caret-top p 1)))
    (let ([from-upstream (read-move p -1 #f 1)] [from-downstream (read-move p 1 #f 1)])
      (check (not (equal? (car from-upstream) (car from-downstream))))
      (test-browser:press! page "C-f C-b")
      (settle!)
      (views:set-cursor-side! (cursor) -1)
      (test-browser:wait-for-applied page)
      (settle!)
      (check (caret-agrees?))
      (test-browser:press! page "<down>")
      (settle!)
      (check-equal? (list (car from-upstream) (cadr from-upstream)) (place))
      (go! p)
      (check-equal? 1 (views:cursor-side (cursor)))
      (check (caret-agrees?))
      (test-browser:press! page "<down>")
      (settle!)
      (check-equal? (list (car from-downstream) (cadr from-downstream)) (place)))))

(test "Down on the last row raises that the buffer ends and moves nothing; Up from the empty last line lands on the row above"
  (go! (- (document:length doc) 1))
  (let ([at (place)])
    (check-equal? '((editing:next-line "end of buffer"))
      (map (lambda (r) (list (condition-who r) (condition-message r)))
           (test-runner:reports-during (lambda () (test-browser:press! page "<down>") (settle!)) 1)))
    (check-equal? at (place))
    (check-move! "<up>" -1 #f)))

(test "the upstream side of a position laid once, as on an empty line, is that one place: the caret is painted there and a move goes on from it"
  (go! (line-start 3))
  (let ([downstream (read-move (line-start 3) 1 #f 1)])
    (views:set-cursor-side! (cursor) -1)
    (test-browser:wait-for-applied page)
    (settle!)
    (check (caret-agrees?))
    (test-browser:press! page "<down>")
    (settle!)
    (check-equal? (list (car downstream) (cadr downstream)) (place))))

(define (mouse! type x y . more)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (append (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))) more)))))

(test "a cursor put by a click, on a row that is not its line's first, moves by rows from there as the reader does"
  (go! (line-start 2))
  (let* ([target (+ (line-start 9) 130)]
         [at (evaluate (views-test/reader:call "caret" id (source) target 1))]
         [x (+ (field at "x") 1)] [y (/ (+ (field at "top") (field at "bottom")) 2)])
    (mouse! "mousePressed" x y (cons "button" "left") (cons "buttons" 1) (cons "clickCount" 1))
    (mouse! "mouseReleased" x y (cons "button" "left") (cons "buttons" 0) (cons "clickCount" 1))
    (test-runner:wait-until (lambda () (= target (views:point v))))
    (settle!)
    (set! differed 0)
    (let ([first (check-move! "<down>" 1 #f)])
      (check-move! "<down>" 1 (caddr first))
      (check (> differed 0)))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
