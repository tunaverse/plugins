#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (commands) (keys) (options) (views) (layout) (buffers) (document) (editing)
        (dired) (dired-test) (views-test settled) (views-test box) (views-test reader) (views-test carets))

(for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("alpha.txt" "beta.txt" "gamma.txt" "delta.txt"))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b (dired:visit (dired-test:home-path "d")))

(layout:switch-to-buffer b)

(dired:open (dired-test:home-path "d"))

(define v (layout:selected-view))

;; A listing does not wrap its lines, and moves by rows only in a view
;; whose user has turned wrapping on.
(views:set-option! v views:wrap-lines #t)

(define (settle!) (views-test/settled:settle! page (views:id v)))

(test-browser:wait-for-applied page)
(settle!)

(commands:define-command (row-down)
  "Moves a row down, whatever the listing's keys give to the command that does."
  (editing:next-line 1))

(commands:define-command (row-up)
  "Moves a row up, whatever the listing's keys give to the command that does."
  (editing:previous-line 1))

(keys:bind! keys:global "<f5>" row-down)
(keys:bind! keys:global "<f6>" row-up)

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (place) (let ([c (car (views:cursors v))]) (list (views:cursor-point c) (views:cursor-side c))))

(define goal #f)

;; One press of KEY, which moves ROWS rows, read by the reader before it
;; is pressed: the cursor must land where the reader lands it, among the
;; places the server lets a cursor stand, with its caret painted there;
;; a key that moves nothing must say that the buffer ends or begins and
;; one that moves must say nothing. How many rows the reader went.
(define (step! key rows)
  (let* ([source (views-test/reader:runs b)] [stops (views-test/reader:stops b)] [from (place)]
         [want (evaluate (views-test/reader:call "move" (views:id v) source (car from) (cadr from) (or goal 'null) rows stops))]
         [said (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!))))])
    (check-equal? (list (field want "pos") (field want "side")) (place))
    (check-equal? (cond [(not (equal? from (place))) '()] [(> rows 0) '("end of buffer")] [else '("beginning of buffer")]) said)
    (check-equal? '() (views-test/carets:untrue page v source stops))
    (set! goal (field want "x"))
    (field want "went")))

;; How many rows KEY goes before it goes none, at most twenty.
(define (run! key rows)
  (let loop ([went 0])
    (if (or (= went 20) (= 0 (step! key rows))) went (loop (+ went 1)))))

(test "the commands that move by rows, called in a listing that wraps its lines, go through its entries to where the reader lands them, with the goal at a name's start, left of the names under the header's text, inside the names and past every row's end, and pass the folder's header, where no cursor stands: above the first entry the buffer begins"
  (check-equal? '("  ." "  .." "  alpha.txt" "  beta.txt" "  delta.txt" "  gamma.txt") (dired-test:lines b))
  (for-each
    (lambda (x)
      (dired-test:goto! "beta.txt")
      (test-browser:wait-for-applied page)
      (settle!)
      (set! goal #f)
      (check-equal? 1 (step! "<f5>" 1))
      (when x
        (views:set-cursor-goal-x! (car (views:cursors v)) x)
        (set! goal x))
      (check-equal? 4 (run! "<f6>" -1))
      (check-equal? "." (dired-test:point-name))
      (check-equal? 5 (run! "<f5>" 1))
      (check-equal? "gamma.txt" (dired-test:point-name)))
    '(#f 10.0 336.0 5000.0)))
