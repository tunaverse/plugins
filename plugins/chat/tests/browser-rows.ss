#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (views) (buffers) (document) (editing) (chat) (chat conversation)
        (chat-test fake-talks) (chat-test fake-agents) (chat-test) (views-test settled) (views-test box) (views-test reader)
        (views-test carets) (views-test stops))

(define page (test-browser:open (page-options [width 700] [height 700]) views-test/reader:script))

(views-test/box:install! page)

(define (evaluate js) (views-test/settled:evaluate page js))

(evaluate views-test/settled:install-js)

(define e (chat-test/fake-talks:start 'echo (getenv "HOME")))

(chat/conversation:show! e)

(define b (chat/conversation:buffer e))

(chat-test/fake-talks:add! e 'user "A question")
(chat-test/fake-talks:reply! e "An answer of one line.\n\n")
(chat-test/fake-talks:ask! e "d1" "Clear?" 'buttons)

(define v (chat-test:view))

(define (settle!) (views-test/settled:settle! page (views:id v)))

(test-browser:wait-for-applied page)
(settle!)

;; The reader tells a drawn line by its text, and a chat holds more
;; than one empty line, so the prompt is given some.
(views:set-point! v (chat/conversation:prompt-start e))
(test-browser:type! page "a draft of some words")
(settle!)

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

;; How many rows KEY goes before it goes none, at most thirty.
(define (run! key rows)
  (let loop ([went 0])
    (if (or (= went 30) (= 0 (step! key rows))) went (loop (+ went 1)))))

(test "Up and Down in a chat that shows a question with buttons go through the transcript, the question and the prompt to where the reader lands them, with the goal at the left, at places on and between the two buttons, past the last button and at the view's right: in the row of buttons, whose own text holds no stop, on a button"
  (check-equal? 1 (length (test-browser:call (lambda () (page-query page ".node[data-tuna-at~=\"stops-children\"] > .chat-actions")))))
  (for-each
    (lambda (x)
      (views:set-point! v (chat/conversation:prompt-start e))
      (test-browser:wait-for-applied page)
      (settle!)
      (set! goal #f)
      (step! "<up>" -1)
      (when x
        (views:set-cursor-goal-x! (car (views:cursors v)) x)
        (set! goal x))
      (let* ([up (run! "<up>" -1)] [down (run! "<down>" 1)])
        (check (> up 2))
        (check-equal? (+ up 1) down)))
    '(#f 22.0 30.0 38.0 60.0 120.0 5000.0)))

(test "the page puts a cursor where Tuna does at every place in the lines of a conversation, its queue, its question and its prompt"
  (chat-test/fake-talks:add! e 'user "Two lines\nof a question")
  (chat-test/fake-talks:add! e 'thinking "Pondering")
  (chat-test/fake-talks:reply! e "Some **bold *both*** and `code`, a [link](https://example.org) **at the end**\n\n- one\n- **two**\n\n| a | bb |\n|---|---|\n| *one* | two |\n\n```scheme\n(f x)\n```\n\n")
  (chat-test/fake-talks:queue! e '("first") '("second"))
  (test-runner:wait-until (lambda () (equal? (evaluate (format "+document.getElementById('view-~a').dataset.version" (views:id v))) (buffers:version b))))
  (settle!)
  (views-test/stops:check-stops! page))
