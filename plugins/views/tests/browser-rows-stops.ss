(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (json) (haml) (views) (layout) (buffers) (document)
        (editing) (options) (views-test settled) (views-test box) (views-test reader))

(define early
  (string-append
    ";(() => { window.__errors = []; window.addEventListener('error', (e) => window.__errors.push(String(e.message))); })();"
    views-test/reader:script))

(define page (test-browser:open (page-options [width 400] [height 700]) early))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(buffers:define-kind stops-page (content nodes))
(buffers:define-kind stops-para)
(buffers:define-kind stops-word (inline))
(buffers:define-kind stops-none (inline) (stops none))
(buffers:define-kind stops-held (inline) (stops children))
(buffers:define-kind stops-row (stops none))
(buffers:define-kind stops-chip (inline)
  (draw (lambda (node view) (haml (:span ([style "padding: 0 7px"]) (views:draw-children view node))))))

(define v (layout:selected-view))

(define id (views:id v))

(define b #f)

(define source #f)

(define stops #f)

(define (settle!) (views-test/settled:settle! page id))

(define (show! buffer)
  (set! b buffer)
  (set! source (views-test/reader:runs buffer))
  (set! stops (views-test/reader:stops buffer))
  (layout:switch-to-buffer buffer)
  (test-browser:wait-for-applied page)
  (settle!))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (now) (buffers:document b))

(define (cursor) (car (views:cursors v)))

(define (place-of c) (list (views:cursor-point c) (views:cursor-side c)))

(define (place) (place-of (cursor)))

(define (read-move pos side goal rows)
  (let ([r (evaluate (views-test/reader:call "move" id source pos side (or goal 'null) rows stops))])
    (and (pair? r) (list (field r "pos") (field r "side") (field r "x") (field r "went")))))

(define (caret-agrees?)
  (let ([painted (test-browser:call (lambda () (views-test/box:caret page id)))]
        [want (evaluate (views-test/reader:call "caret" id source (views:point v) (views:cursor-side (cursor)) stops))])
    (and painted (pair? want)
         (< (abs (- (rectangle-x painted) (field want "x"))) 2.5)
         (< (- (field want "top") 1) (+ (rectangle-y painted) (/ (rectangle-height painted) 2)) (+ (field want "bottom") 1)))))

(define goal #f)

(define (go! pos)
  (views:set-point! v pos)
  (test-browser:wait-for-applied page)
  (settle!)
  (set! goal #f))

;; The goal of the run of moves by rows that the last key belongs to.
(define (aim! x)
  (views:set-cursor-goal-x! (cursor) x)
  (set! goal x))

(define (pressing key)
  (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!)))))

(define ends '("end of buffer"))
(define begins '("beginning of buffer"))

;; One press of KEY, which moves ROWS rows. The reader reads the move
;; before the key is pressed: the cursor must land where it says, on the
;; side it says, with its caret painted there; a key that moves nothing
;; must say that the buffer ends or begins, and one that moves must say
;; nothing. How many rows the reader went.
(define (step! key rows)
  (let* ([from (place)] [want (read-move (car from) (cadr from) goal rows)] [reports (pressing key)])
    (check-equal? (list (car want) (cadr want)) (place))
    (check-equal? (cond [(not (equal? from (place))) '()] [(> rows 0) ends] [else begins]) reports)
    (check (caret-agrees?))
    (set! goal (caddr want))
    (cadddr want)))

(define (walk! key rows steps)
  (let loop ([k 0] [passed '()])
    (if (= k steps)
        (reverse passed)
        (let ([went (step! key rows)])
          (check-equal? rows went)
          (loop (+ k 1) (cons (views:point v) passed))))))

(define (at text)
  (let* ([doc (now)] [n (string-length text)])
    (let loop ([p 0])
      (cond
        [(> (+ p n) (document:length doc)) (assertion-violation 'at "not in the buffer" text)]
        [(equal? text (buffers:text-between doc p (+ p n))) p]
        [else (loop (+ p 1))]))))

;; Each node of KIND in the buffer, as its start and its end.
(define (nodes-of kind)
  (let* ([doc (now)] [name (buffers:kind-name (buffers:constructor-kind kind))])
    (let loop ([p 0] [found '()])
      (if (= p (document:length doc))
          (reverse found)
          (let ([t (document:token doc p)])
            (loop (+ p 1)
                  (if (and (document:node? t) (eq? (document:node-kind t) name))
                      (cons (cons p (document:node-end t)) found)
                      found)))))))

(define (inside? p ranges) (exists (lambda (r) (< (car r) p (cdr r))) ranges))

(define barred
  (buffers:make (buffers:free-name "barred")
    (stops-page '()
      (stops-para '() "a first line of plain text\n")
      (stops-para '() "ab " (stops-none '() "no cursor stands in this") " cd\n")
      (stops-para '() (stops-none '() "this starts its line") " and text ends it\n")
      (stops-para '() "text starts this, " (stops-none '() "this ends its line") "\n")
      (stops-para '() (stops-none '() "alone on its own line") "\n")
      (stops-para '() "a line of plain text in the middle\n")
      (stops-para '() "the last, " (stops-none '() "which ends the buffer") "\n"))))

(test "Down and Up over lines that hold text no cursor can stand in, with the goal at the left, in the middle and past every row's end, land each time where the reader lands them, never inside that text, and paint the caret there: on a node's edge where the row holds nothing nearer"
  (show! barred)
  (let ([nodes (nodes-of stops-none)])
    (check-equal? 5 (length nodes))
    (for-each
      (lambda (x)
        (go! (+ (at "a first") 2))
        (step! "<down>" 1)
        (step! "<up>" -1)
        (when x (aim! x))
        (let* ([down (walk! "<down>" 1 6)] [up (walk! "<up>" -1 6)])
          (check (not (exists (lambda (p) (inside? p nodes)) (append down up))))))
      '(#f 150.0 5000.0))))

(test "a cursor at either edge of such a node, where the node starts its line, ends it, stands alone on it or ends the buffer, has its caret at that edge, and Down and Up from it land where the reader lands them; Down from the last row says that the buffer ends"
  (show! barred)
  (for-each
    (lambda (node)
      (for-each
        (lambda (edge)
          (go! edge)
          (check-equal? edge (views:point v))
          (check (caret-agrees?))
          (step! "<down>" 1)
          (go! edge)
          (step! "<up>" -1))
        (list (car node) (cdr node))))
    (nodes-of stops-none))
  (go! (cdr (car (reverse (nodes-of stops-none)))))
  (check-equal? 0 (step! "<down>" 1)))

(test "a row's end where the line ends is the downstream side of its position, as before, so Up in the first row from there moves nothing and says that the buffer begins"
  (show! barred)
  (go! (+ (at "a first") 2))
  (step! "<down>" 1)
  (aim! 5000.0)
  (check-equal? -1 (step! "<up>" -1))
  (check-equal? (list (+ (at "plain text") 10) 1) (place))
  (check-equal? 0 (step! "<up>" -1)))

(define rows
  (buffers:make (buffers:free-name "rows")
    (stops-page '()
      (stops-para '() "one\n")
      (stops-row '() "no cursor stands in this row\n")
      (stops-para '() "two\n")
      (stops-para '() "three\n")
      (stops-row '() "nor in this one\n")
      (stops-row '() "nor in this\n")
      (stops-row '() "nor this\n")
      (stops-para '() "four\n")
      (stops-row '() "and none after the last line\n"))))

(test "a row that holds only text no cursor can stand in is passed and not counted, one such row or three, down and up, with a count of one, two and three; where only such rows are left the move says that the buffer ends and the cursor stays"
  (show! rows)
  (let ([one (+ (at "one") 1)] [two (+ (at "two") 1)] [three (+ (at "three") 1)] [four (+ (at "four") 1)])
    (go! one)
    (check-equal? (list two three four) (walk! "<down>" 1 3))
    (check-equal? 0 (step! "<down>" 1))
    (check-equal? four (views:point v))
    (check-equal? (list three two one) (walk! "<up>" -1 3))
    (check-equal? 0 (step! "<up>" -1))
    (check-equal? 2 (step! "C-u 2 <down>" 2))
    (check-equal? three (views:point v))
    (check-equal? -2 (step! "C-u 2 <up>" -2))
    (check-equal? 3 (step! "C-u 3 <down>" 3))
    (check-equal? four (views:point v))
    (check-equal? -3 (step! "C-u 3 <up>" -3))
    (check-equal? one (views:point v))
    (check-equal? 3 (step! "C-u 7 <down>" 7))
    (check-equal? four (views:point v))))

(test "of two cursors, one whose way lies over text no cursor can stand in and one whose way does not, each lands where the reader lands it alone, in one move"
  (show! barred)
  (go! (+ (at "a first") 12))
  (let ([other (views:add-cursor! v (+ (at "a line of plain") 12))])
    (test-browser:wait-for-applied page)
    (settle!)
    (let ([want (map (lambda (c) (let ([w (read-move (views:cursor-point c) (views:cursor-side c) #f 1)]) (list (car w) (cadr w))))
                     (views:cursors v))])
      (check (inside? (+ (at "a first") 12 (- (at "ab ") (at "a first"))) (nodes-of stops-none)))
      (check-equal? '() (pressing "<down>"))
      (check-equal? want (map place-of (views:cursors v)))
      (check (not (exists (lambda (c) (inside? (views:cursor-point c) (nodes-of stops-none))) (views:cursors v)))))
    (views:remove-cursor! v other)))

(define held
  (buffers:make (buffers:free-name "held")
    (stops-page '()
      (stops-para '() "a first line of plain text, long\n")
      (stops-para '() "ab " (stops-held '() "own " (stops-word '() "child") " text " (stops-word '() "more") " own") " cd\n")
      (stops-para '() (stops-held '() "own text first " (stops-word '() "child") " and last") "\n")
      (stops-para '() "a last line of plain text, long\n"))))

(test "in a node whose own text holds no stop and whose children's does, a move by rows lands in a child or outside the node, wherever the goal lies"
  (show! held)
  (let* ([nodes (nodes-of stops-held)] [children (nodes-of stops-word)]
         [own? (lambda (p) (and (inside? p nodes) (not (exists (lambda (r) (<= (+ (car r) 1) p (- (cdr r) 1))) children))))])
    (for-each
      (lambda (x)
        (go! (+ (at "a first") 2))
        (step! "<down>" 1)
        (step! "<up>" -1)
        (when x (aim! x))
        (let* ([down (walk! "<down>" 1 3)] [up (walk! "<up>" -1 3)])
          (check (not (exists own? (append down up))))))
      '(#f 60.0 110.0 160.0 220.0 5000.0))))

(define (wrapped words)
  (buffers:make (buffers:free-name "wrapped")
    (stops-page '()
      (apply stops-para '() (append words (list "\n")))
      (stops-para '() "a last line of plain text\n"))))

(define (numbered kind text) (map (lambda (i) (kind '() (format text i))) (iota 30)))

;; The rows the view's first line is laid in, as the reader finds them.
(define (row-count)
  (vector-length (evaluate (views-test/reader:call "rows" id source))))

(test "where a line wraps between two nodes, with a hyphen or a space ending the upper one or with room between them, a move lands at the upper row's end and at the lower row's start, where the reader lands it, and the caret is painted on that row: the walk up through every row and down again ends where it began"
  (for-each
    (lambda (words)
      (show! (wrapped words))
      (let ([rows (- (row-count) 1)] [start (+ (at "a last") 3)])
        (check (> rows 3))
        (for-each
          (lambda (x)
            (go! start)
            (step! "<up>" -1)
            (aim! x)
            (walk! "<up>" -1 (- rows 1))
            (check-equal? 0 (step! "<up>" -1))
            (walk! "<down>" 1 (- rows 1))
            (check-equal? 1 (step! "<down>" 1))
            (check-equal? 0 (step! "<down>" 1)))
          '(0.0 5000.0)))
      (buffers:kill! b))
    (list (numbered stops-word "wo~3,'0d-") (numbered stops-word "wo~3,'0d ") (numbered stops-chip "chip~3,'0d-"))))

(test "the page reported no error"
  (check-equal? '#() (evaluate "window.__errors")))
