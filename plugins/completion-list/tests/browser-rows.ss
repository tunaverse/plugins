#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (commands) (keys) (views) (layout) (buffers) (editing) (minibuffer) (completion)
        (completion-list) (web-test relay) (views-test settled) (views-test box) (views-test reader) (views-test carets))

(define page
  (test-browser:open (page-options [width 700] [height 600]) (string-append web-test/relay:script ";" views-test/reader:script)))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define answer 'waiting)

(commands:define-command (read-word)
  "Reads one of three words and keeps it."
  (set! answer (completion:read "Word: " (list (completion:source (candidates '#("alpha" "apple" "banana")))) #f)))

(keys:bind! keys:global "C-c w" read-word)

(define (count-line) (test-browser:call (lambda () (map element-text (page-query page ".completion-list-count")))))

;; The questions the page's scrollers have answered.
(define (answers)
  (length (filter (lambda (body) (and (string? body) (string-contains body "\"q\":")))
                  (vector->list (evaluate "window.__relay.log")))))

(define (string-contains s part)
  (let ([n (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i n) (string-length s))
           (or (string=? part (substring s i (+ i n))) (loop (+ i 1)))))))

(test "Down and Up in a read that lists its candidates select the next and the one before, and ask the page nothing about the prompt's rows: the list takes the keys from the commands that move by rows"
  (test-browser:press! page "C-c w")
  (test-runner:wait-until (lambda () (equal? '("1/3") (count-line))) count-line)
  (let ([before (answers)])
    (check-equal? '()
      (test-runner:reports-during
        (lambda ()
          (test-browser:press! page "<down>")
          (check-equal? '("2/3") (count-line))
          (test-browser:press! page "<down>")
          (check-equal? '("3/3") (count-line))
          (test-browser:press! page "<up>")
          (check-equal? '("2/3") (count-line)))))
    (check-equal? before (answers)))
  (test-browser:press! page "RET")
  (check-equal? "apple" answer))

(commands:define-command (row-down)
  "Moves a row down, whatever the keys in force give to the command that does."
  (editing:next-line 1))

(commands:define-command (row-up)
  "Moves a row up, whatever the keys in force give to the command that does."
  (editing:previous-line 1))

(keys:bind! keys:global "C-c d" row-down)
(keys:bind! keys:global "C-c u" row-up)

(define (view) (minibuffer:prompt-view (minibuffer:current-prompt)))

(define (settle!) (views-test/settled:settle! page (views:id (view))))

(define (field alist name) (let ([p (assoc name alist)]) (and p (cdr p))))

;; The prompt's text as the reader takes it. The list's count is drawn
;; in the list's line and is no text of the buffer.
(define (source)
  (let ([count (car (count-line))])
    (vector-map
      (lambda (line)
        (let ([parts (field line "parts")])
          (if (and (= 1 (vector-length parts)) (string=? "" (vector-ref (vector-ref parts 0) 1)))
              (cons (cons "parts" (vector (vector (vector-ref (vector-ref parts 0) 0) count 0))) (remp (lambda (f) (equal? "parts" (car f))) line))
              line)))
      (views-test/reader:runs (views:buffer (view))))))

(define (place) (let ([c (car (views:cursors (view)))]) (list (views:cursor-point c) (views:cursor-side c))))

(define (reports key)
  (map condition-message (test-runner:reports-during (lambda () (test-browser:press! page key) (settle!)))))

(test "while a read lists its candidates no key reaches the commands that move by rows; called by another command they move by the rows of the input, to where the reader lands them, out of the question, and pass the row of the list, where no cursor stands: from the input's last row the buffer ends"
  (test-browser:press! page "C-c w")
  (test-runner:wait-until (lambda () (equal? '("1/3") (count-line))) count-line)
  (check-equal? '(() ())
    (map (lambda (command) (views:with-view (view) (keys:where-is (test-browser:client page) command)))
         (list editing:next-line editing:previous-line)))
  (minibuffer:set-input! (minibuffer:current-prompt) (apply string-append (map (lambda (i) (format "word~a " i)) (iota 30))))
  (test-browser:wait-for-applied page)
  (settle!)
  (test-browser:press! page "C-a")
  (settle!)
  (let* ([stops (views-test/reader:stops (views:buffer (view)))]
         [goal #f]
         [read (lambda (rows)
                 (let ([r (evaluate (views-test/reader:call "move" (views:id (view)) (source) (car (place)) (cadr (place)) (or goal 'null) rows stops))])
                   (list (field r "pos") (field r "side") (field r "went"))))]
         [step (lambda (key rows)
                 (let* ([from (place)] [want (read rows)] [said (reports key)])
                   (check-equal? (list (car want) (cadr want)) (place))
                   (check-equal? (cond [(not (equal? from (place))) '()] [(> rows 0) '("end of buffer")] [else '("beginning of buffer")]) said)
                   (check-equal? '() (views-test/carets:untrue page (view) (source) stops))
                   (caddr want)))])
    ;; How many rows KEY goes before it goes none, at most ten.
    (let* ([run (lambda (key rows)
                  (let loop ([went 0])
                    (if (or (= went 10) (= 0 (step key rows))) went (loop (+ went 1)))))]
           [down (run "C-c d" 1)]
           [up (begin
                 (views:set-cursor-goal-x! (car (views:cursors (view))) 10.0)
                 (set! goal 10.0)
                 (run "C-c u" -1))])
      (check (<= 2 down 9))
      (check-equal? down up)
      (check-equal? (minibuffer:input-start (minibuffer:current-prompt)) (car (place)))))
  (test-browser:press! page "C-g"))
