#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (layout))

(define notes (buffers:make (buffers:free-name "notes") "one two three\nfour five six\nseven\n"))
(define v (views:make notes))
(define c (car (views:cursors v)))

(test "a cursor is on the downstream side with no goal until it is set otherwise"
  (check-equal? '(1 #f #f) (list (views:cursor-side c) (views:cursor-goal c) (views:cursor-goal-x c))))

(test "a cursor keeps the side and the pixel goal it is given, and a pixel goal and a column are never both kept"
  (views:set-cursor! c 5 #f)
  (views:set-cursor-side! c -1)
  (views:set-cursor-goal-x! c 120)
  (check-equal? '(-1 #f 120.0) (list (views:cursor-side c) (views:cursor-goal c) (views:cursor-goal-x c)))
  (views:set-cursor-goal! c 4)
  (check-equal? '(4 #f) (list (views:cursor-goal c) (views:cursor-goal-x c)))
  (views:set-cursor-goal-x! c 7.5)
  (check-equal? '(#f 7.5) (list (views:cursor-goal c) (views:cursor-goal-x c)))
  (views:set-cursor-goal-x! c #f)
  (check-equal? #f (views:cursor-goal-x c)))

(test "moving a cursor puts it on the downstream side and clears both goals"
  (views:set-cursor-side! c -1)
  (views:set-cursor-goal-x! c 33)
  (views:set-cursor! c 6 #f)
  (check-equal? '(1 #f #f) (list (views:cursor-side c) (views:cursor-goal c) (views:cursor-goal-x c)))
  (views:set-cursor-side! c -1)
  (views:set-point! v 9)
  (check-equal? 1 (views:cursor-side c)))

(test "an edit at or before a cursor ends its upstream side, and an edit after it does not"
  (views:set-cursor! c 5 #f)
  (views:set-cursor-side! c -1)
  (buffers:replace! notes 9 9 "x")
  (check-equal? '(5 -1) (list (views:cursor-point c) (views:cursor-side c)))
  (buffers:replace! notes 5 5 "y")
  (check-equal? '(5 1) (list (views:cursor-point c) (views:cursor-side c)))
  (views:set-cursor-side! c -1)
  (buffers:replace! notes 2 3 "")
  (check-equal? '(4 1) (list (views:cursor-point c) (views:cursor-side c))))

(test "each cursor has a side and a goal of its own"
  (let ([d (views:add-cursor! v 12)])
    (views:set-cursor-side! d -1)
    (views:set-cursor-goal-x! d 40)
    (check-equal? '((1 #f) (-1 40.0)) (map (lambda (c) (list (views:cursor-side c) (views:cursor-goal-x c))) (views:cursors v)))
    (views:remove-cursor! v d)))

(test "a side that is no side, a goal that is no length and a value that is no cursor are refused"
  (check-raises (test-runner:raised-with 'views:set-cursor-side! "not a side, 1 or -1") (views:set-cursor-side! c 0))
  (check-raises (test-runner:raised-with 'views:set-cursor-side! "not a cursor") (views:set-cursor-side! 'c 1))
  (check-raises (test-runner:raised-with 'views:cursor-side "not a cursor") (views:cursor-side 5))
  (check-raises (test-runner:raised-with 'views:set-cursor-goal-x! "not a length in pixels or #f") (views:set-cursor-goal-x! c 'x))
  (check-raises (test-runner:raised-with 'views:set-cursor-goal-x! "not a length in pixels or #f") (views:set-cursor-goal-x! c +inf.0))
  (check-raises (test-runner:raised-with 'views:cursor-goal-x "not a cursor") (views:cursor-goal-x 5)))
