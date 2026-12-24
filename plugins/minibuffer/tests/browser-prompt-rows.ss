#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (buffers) (editing) (ask) (minibuffer)
        (commands) (keys) (views-test settled) (views-test box) (views-test reader) (views-test carets))

(define page (test-browser:open (page-options [width 700] [height 600]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define answer 'waiting)

(commands:define-command (ask-name)
  "Reads a line and keeps it."
  (set! answer (ask:line "Name: ")))

(commands:define-command (ask-choice)
  "Reads one key and keeps its option's value."
  (set! answer (ask:multiple-choice "Go on? " (list (ask:option "y" "yes" 'yes) (ask:option "n" "no" 'no)))))

(keys:bind! keys:global "C-c l" ask-name)
(keys:bind! keys:global "C-c k" ask-choice)

(define (prompt) (minibuffer:current-prompt))

(define (view) (minibuffer:prompt-view (prompt)))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

(define (start! key)
  (set! answer 'waiting)
  (test-browser:press! page key)
  (test-runner:wait-until
    (lambda () (pair? (test-browser:call (lambda () (page-query page ".minibuffer-question"))))))
  (settle!))

(define (failures thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(define (press-failing key)
  (failures (lambda () (test-browser:press! page key) (settle!))))

(define (press-reporting key)
  (map (lambda (r) (list (condition-who r) (condition-message r)))
       (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!)))))

(define ends '((editing:next-line "end of buffer")))
(define begins '((editing:previous-line "beginning of buffer")))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

;; Where the question's text ends on the page, and the row it ends on.
(define (question-end)
  (evaluate (format (string-append
                      "(() => { const rects = document.querySelector('#view-~a .minibuffer-question').getClientRects();"
                      " const r = rects[rects.length - 1]; return { x: r.right, top: r.top, bottom: r.bottom }; })()")
                    (views:id (view)))))

(define (caret)
  (let ([id (views:id (view))])
    (test-browser:call (lambda () (views-test/box:caret page id)))))

(define (caret-at-question-end?)
  (let ([c (caret)] [q (question-end)])
    (and c
         (< (abs (- (rectangle-x c) (field q "x"))) 2.5)
         (< (field q "top") (+ (rectangle-y c) (/ (rectangle-height c) 2)) (field q "bottom")))))

(define (source) (views-test/reader:runs (views:buffer (view))))

(define (read-move pos goal rows)
  (let ([r (evaluate (views-test/reader:call "move" (views:id (view)) (source) pos 1 (or goal 'null) rows))])
    (and (pair? r) (list (field r "pos") (field r "x") (field r "went")))))

(test "a prompt whose input is empty paints its caret where the question ends, whether it reads a line or one key"
  (start! "C-c l")
  (check (caret-at-question-end?))
  (test-browser:press! page "C-g")
  (start! "C-c k")
  (check (caret-at-question-end?))
  (test-browser:press! page "n")
  (check-equal? 'no answer))

(test "Down and Up in a prompt of one row say that the buffer ends and begins and move nothing: with the input empty, at the end of its text, and at its start, where the question's end stands at the same place"
  (start! "C-c l")
  (check-equal? (list ends begins) (list (press-failing "<down>") (press-failing "<up>")))
  (test-browser:type! page "abc")
  (settle!)
  (check-equal? (list ends begins) (list (press-failing "<down>") (press-failing "<up>")))
  (check-equal? (minibuffer:input-end (prompt)) (views:point (view)))
  (test-browser:press! page "C-a")
  (settle!)
  (check-equal? (list ends begins) (list (press-failing "<down>") (press-failing "<up>")))
  (check-equal? (minibuffer:input-start (prompt)) (views:point (view)))
  (check-equal? '() (views-test/carets:untrue page (view) (source)))
  (test-browser:press! page "RET")
  (check-equal? "abc" answer))

(test "Down and Up at a one-key question move nothing, and the question goes on waiting for its key"
  (start! "C-c k")
  (check-equal? (list ends begins) (list (press-failing "<down>") (press-failing "<up>")))
  (check-equal? 'waiting answer)
  (test-browser:press! page "y")
  (check-equal? 'yes answer))

(test "in an input that wraps over several rows, Down and Up move by the rows the page lays out, to where an independent reading of the page lands them"
  (start! "C-c l")
  (minibuffer:set-input! (prompt) (apply string-append (map (lambda (i) (format "word~a " i)) (iota 40))))
  (test-browser:press! page "C-a C-u 9 C-f")
  (settle!)
  (let* ([start (views:point (view))] [first (read-move start #f 1)] [goal (cadr first)])
    (check-equal? 1 (caddr first))
    (check-equal? '() (press-reporting "<down>"))
    (check-equal? (car first) (views:point (view)))
    (check-equal? '() (views-test/carets:untrue page (view) (source)))
    (let ([second (read-move (views:point (view)) goal 1)])
      (check-equal? 1 (caddr second))
      (check-equal? '() (press-reporting "<down>"))
      (check-equal? (car second) (views:point (view))))
    (let ([back (read-move (views:point (view)) goal -2)])
      (check-equal? '() (press-reporting "C-u 2 <up>"))
      (check-equal? (list start start) (list (car back) (views:point (view))))
      (check-equal? '() (views-test/carets:untrue page (view) (source)))))
  (test-browser:press! page "C-g"))

(define (cursor) (car (views:cursors (view))))

(define (place) (list (views:point (view)) (views:cursor-side (cursor))))

(define (stops) (views-test/reader:stops (views:buffer (view))))

(define goal #f)

;; One press of KEY, which moves ROWS rows, read by the reader before it
;; is pressed: the cursor must land where the reader lands it, among the
;; places the server lets a cursor stand, with its caret painted there;
;; a key that moves nothing must say that the buffer ends or begins and
;; one that moves must say nothing. How many rows the reader went.
(define (step! key rows)
  (let* ([from (place)]
         [want (evaluate (views-test/reader:call "move" (views:id (view)) (source) (car from) (cadr from) (or goal 'null) rows (stops)))]
         [reports (press-reporting key)])
    (check-equal? (list (field want "pos") (field want "side")) (place))
    (check-equal? (cond [(not (equal? from (place))) '()] [(> rows 0) ends] [else begins]) reports)
    (check-equal? '() (views-test/carets:untrue page (view) (source) (stops)))
    (set! goal (field want "x"))
    (field want "went")))

(define (rows-of-input)
  (vector-length (evaluate (views-test/reader:call "rows" (views:id (view)) (source)))))

(test "in an input of several rows after a question, Down and Up from every row, with the goal under the question, in the middle of a row and past every row's end, land where the reader lands them, in the input and never in the question; Down in the last row and Up in the first move nothing and say that the buffer ends and begins"
  (start! "C-c l")
  (minibuffer:set-input! (prompt) (apply string-append (map (lambda (i) (format "word~a " i)) (iota 60))))
  (settle!)
  (let ([rows (rows-of-input)] [first (minibuffer:input-start (prompt))])
    (check (> rows 4))
    (for-each
      (lambda (x)
        (test-browser:press! page "C-a")
        (settle!)
        (set! goal #f)
        (check-equal? first (views:point (view)))
        (check-equal? 1 (step! "<down>" 1))
        (views:set-cursor-goal-x! (cursor) x)
        (set! goal x)
        (let down ([k 2])
          (when (< k rows)
            (check-equal? 1 (step! "<down>" 1))
            (check (>= (views:point (view)) first))
            (down (+ k 1))))
        (let ([last (place)])
          (check-equal? 0 (step! "<down>" 1))
          (check-equal? last (place)))
        (let up ([k 1])
          (when (< k rows)
            (check-equal? -1 (step! "<up>" -1))
            (check (>= (views:point (view)) first))
            (up (+ k 1))))
        (let ([top (place)])
          (check-equal? 0 (step! "<up>" -1))
          (check-equal? top (place))))
      '(10.0 300.0 5000.0))
    (check-equal? 2 (step! "C-u 2 <down>" 2))
    (check-equal? -2 (step! "C-u 2 <up>" -2)))
  (test-browser:press! page "C-g"))

;; The keys that reach COMMAND through the keymaps in force for a key
;; typed at the prompt.
(define (keys-of command) (views:with-view (view) (keys:where-is (test-browser:client page) command)))

(test "every key that the keymaps in force give to the commands that move by rows while a prompt holds the input moves, in an input of several rows, to where the reader lands it, out of the question, or says that the buffer ends or begins and moves nothing; at a one-key question each says that and the question goes on waiting"
  (start! "C-c l")
  (minibuffer:set-input! (prompt) (apply string-append (map (lambda (i) (format "word~a " i)) (iota 60))))
  (settle!)
  (for-each
    (lambda (command rows)
      (let ([keys (keys-of command)] [first (minibuffer:input-start (prompt))])
        (check (pair? keys))
        (for-each
          (lambda (key)
            (test-browser:press! page "C-a")
            (settle!)
            (set! goal #f)
            (check-equal? 2 (step! "C-u 2 <down>" 2))
            (views:set-cursor-goal-x! (cursor) 10.0)
            (set! goal 10.0)
            (check-equal? rows (step! key rows))
            (step! key rows)
            (step! key rows)
            (check (>= (views:point (view)) first)))
          keys)))
    (list editing:next-line editing:previous-line)
    '(1 -1))
  (test-browser:press! page "C-g")
  (start! "C-c k")
  (for-each
    (lambda (command said)
      (let ([keys (keys-of command)])
        (check (pair? keys))
        (for-each (lambda (key) (check-equal? said (press-failing key))) keys)))
    (list editing:next-line editing:previous-line)
    (list ends begins))
  (check-equal? 'waiting answer)
  (test-browser:press! page "y")
  (check-equal? 'yes answer))
