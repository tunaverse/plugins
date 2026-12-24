#!tuna
(import (tuna) (test) (test-user) (layout) (views) (buffers) (tables) (modes) (status-line) (status-line-test) (text))

(define (view) (layout:selected-view))

(define (show! content)
  (let ([b (buffers:make (buffers:free-name "notes") content)])
    (views:set-buffer! (view) b)
    (views:set-point! (view) 1)
    (views:set-mark! (view) #f)
    b))

(test "the word count is not placed, as Emacs's mode line shows none"
  (show! "one two\n")
  (check (not (member "status-line:word-count" (status-line-test:segment-names (view))))))

(test "placed, the word count shows the buffer's words, or the region's when a cursor has one"
  (tables:set! status-line:segments status-line:word-count (status-line:right 60))
  (show! "It's a *bold* move: café, naïve 42.\nitem_one 日本語 テキスト\n")
  (check-equal? "12 words" (status-line-test:segment-text (view) status-line:word-count))
  (views:set-mark! (view) 3)
  (check-equal? "1 word" (status-line:show-word-count (view)))
  (views:set-mark! (view) #f)
  (show! "")
  (check-equal? "0 words" (status-line:show-word-count (view)))
  (tables:remove! status-line:segments status-line:word-count))

(test "an edit or a mode that reads words otherwise counts again"
  (let ([b (show! "It's here\n")])
    (check-equal? "3 words" (status-line:show-word-count (view)))
    (buffers:insert! b 1 "Now ")
    (check-equal? "4 words" (status-line:show-word-count (view)))
    (modes:set-major-mode text:mode b)
    (check-equal? "3 words" (status-line:show-word-count (view)))))

(test "show-word-count checks its view"
  (check-raises (status-line-test:raised? 'status-line:show-word-count "not a view") (status-line:show-word-count 5)))
