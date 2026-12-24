#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (layout) (buffers) (document) (editing)
        (markdown) (markdown-test page) (views-test settled) (views-test box) (views-test reader) (views-test carets))

(define page (test-browser:open (page-options [width 500] [height 700]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define b
  (markdown-test/page:make "*rules*"
    (string-append "A first paragraph, long enough to wrap over more than one row of the page it is shown in.\n\n"
                   "---\n\n"
                   "A second paragraph.\n\n"
                   "---\n\n---\n\n"
                   "A third paragraph, which is the last.\n")))

(layout:switch-to-buffer b)

(define v (layout:selected-view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(test-browser:wait-for-applied page)
(settle!)

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

(define (place) (let ([c (car (views:cursors v))]) (list (views:cursor-point c) (views:cursor-side c))))

(define goal #f)

;; One press of KEY, which moves ROWS rows, read by the reader before it
;; is pressed: the cursor must land where the reader lands it, with its
;; caret painted there; a key that moves nothing must say that the
;; buffer ends or begins and one that moves must say nothing. How many
;; rows the reader went.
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

(define (rows) (vector-length (evaluate (views-test/reader:call "rows" (views:id v) (views-test/reader:runs b)))))

(test "Down and Up through paragraphs with a rule, and two rules, between them pass each rule, which shows no row of text, and land in the paragraph past it where the reader lands them, with the goal at the left and past every row's end"
  (check-equal? 3 (length (test-browser:call (lambda () (page-query page ".rich-text-rule")))))
  (check (> (rows) 3))
  (for-each
    (lambda (x)
      (views:set-point! v 3)
      (test-browser:wait-for-applied page)
      (settle!)
      (set! goal #f)
      (check-equal? 1 (step! "<down>" 1))
      (when x
        (views:set-cursor-goal-x! (car (views:cursors v)) x)
        (set! goal x))
      (check-equal? (- (rows) 2) (run! "<down>" 1))
      (check-equal? (- (rows) 1) (run! "<up>" -1)))
    '(#f 5000.0)))
