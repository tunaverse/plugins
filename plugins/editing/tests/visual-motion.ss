#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (layout) (editing) (undo) (keys) (web) (timers)
        (echo-area) (test-user) (views-test page) (views-test text))

(define desktop (views-test/page:open 400))
(define c (views-test/page:client desktop))

(define v (layout:selected-view))
(define b (buffers:make (buffers:free-name "long") (views-test/text:lines 300)))
(views:set-buffer! v b)

(keys:bind! keys:global "C-c n" editing:next-logical-line)
(keys:bind! keys:global "C-c p" editing:previous-logical-line)

(define (line-start n) (views-test/text:line-start v n))

(define (field value key) (let ([e (assoc key value)]) (and e (cdr e))))

(define (question) (views-test/page:prop (views-test/page:shown-element desktop v) "question"))

(define (text) (document:text (buffers:document b)))

(define (answer! . landings)
  (let* ([q (field (question) "q")]
         [facts (views-test/page:report-item desktop v 10 0 #f)])
    (test-user:settle)
    (web:post-report! c
      (append facts `(("q" . ,q) ("state" . "ok") ("result" . (("at" . ,(views:view-mark v)) ("to" . ,(list->vector landings)))))))
    (test-user:settle)))

(define (start! . lines)
  (views-test/page:set-answer! desktop (lambda (name value) 'null))
  (for-each (lambda (c) (views:remove-cursor! v c)) (cdr (views:cursors v)))
  (views:set-point! v (line-start 12))
  (views:set-mark! v #f)
  (test-user:settle)
  (views-test/page:report! desktop v 10 0 #t)
  (views:set-point! v (line-start (car lines)))
  (for-each (lambda (line) (views:add-cursor! v (line-start line))) (cdr lines))
  (test-user:settle))

(define (press! keys)
  (test-user:press-together! c keys)
  (test-user:settle))

(define (points) (map views:cursor-point (views:cursors v)))

(timers:hold-clock!)

(test "with line-move-visual off next-line and previous-line ask the page nothing and move by the buffer's lines"
  (start! 12)
  (options:set! editing:line-move-visual #f)
  (press! "C-f C-f C-n")
  (check-equal? (list #f (list (+ (line-start 13) 2))) (list (question) (points)))
  (press! "C-p")
  (check-equal? (list #f (list (+ (line-start 12) 2))) (list (question) (points)))
  (options:unset! editing:line-move-visual))

(test "next-logical-line and previous-logical-line ask the page nothing, whatever the option, and keep the run's column"
  (start! 12)
  (press! "C-e C-c n C-c n")
  (check-equal? (list #f (list (- (line-start 15) 1))) (list (question) (points)))
  (press! "C-c p")
  (check-equal? (list #f (list (- (line-start 14) 1))) (list (question) (points))))

(test "a shifted move by rows extends the selection from where the cursor was to where the page lands it"
  (start! 12)
  (press! "S-<down>")
  (check-equal? "move" (field (question) "kind"))
  (answer! (vector (+ (line-start 13) 3) 1 30))
  (check-equal? (list (+ (line-start 13) 3) (line-start 12)) (list (views:point v) (views:mark v)))
  (press! "S-<down>")
  (answer! (vector (+ (line-start 14) 3) 1 30))
  (check-equal? (list (+ (line-start 14) 3) (line-start 12)) (list (views:point v) (views:mark v))))

(test "a cursor the page lands on the other side of its own position has moved: no end is raised"
  (start! 12)
  (press! "C-p")
  (answer! (vector (line-start 12) -1 400))
  (check-equal? (list (line-start 12) -1 400.0) (list (views:point v) (views:cursor-side (car (views:cursors v))) (views:cursor-goal-x (car (views:cursors v))))))

(test "two cursors the page lands on one place become one, and a character typed behind the move is inserted once; undo takes it out and leaves the cursor there, on the downstream side"
  (start! 12 13)
  (let ([before (text)] [at (+ (line-start 14) 1)])
    (press! "C-n x")
    (answer! (vector at -1 9.5) (vector at -1 9.5))
    (check-equal? (list (list (+ at 1)) (+ (string-length before) 1)) (list (points) (string-length (text))))
    (press! "C-/")
    (check-equal? (list before (list at) 1) (list (text) (points) (views:cursor-side (car (views:cursors v)))))))
