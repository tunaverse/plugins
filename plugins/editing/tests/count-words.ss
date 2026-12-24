#!tuna
(import (tuna) (test) (test-user) (keys) (views) (buffers) (document) (editing) (editing-test scene))

(define (view) (editing-test/scene:view))

(define prose "It's a *bold* move: café, naïve 42.\nitem_one 日本語 テキスト\n")

(define (counts b ranges)
  (let-values ([(lines chars) (editing:text-size b ranges)]) (list lines (editing:word-count b ranges) chars)))

(define (whole b) (list (cons 1 (- (document:length (buffers:document b)) 1))))

(define (region! mark point)
  (views:set-point! (view) point)
  (views:set-mark! (view) mark))

(keys:bind! keys:global "C-c w" editing:count-words)

(test "a buffer's lines, words and characters are those Emacs's count-lines, count-words and length give"
  (let ([b (editing-test/scene:show! prose 1)])
    (check-equal? '(2 12 54) (counts b (whole b)))
    (test-user:press! "C-c w")
    (check-equal? '("Buffer has 2 lines, 12 words, and 54 characters") (editing-test/scene:take-said!)))
  (check-equal? '(1 1 2) (let ([b (editing-test/scene:show! "a\n" 1)]) (counts b (whole b))))
  (check-equal? '(2 2 3) (let ([b (editing-test/scene:show! "a\nb" 1)]) (counts b (whole b)))))

(test "an empty range has no line, as Emacs's count-lines from a position to itself"
  (let ([b (editing-test/scene:show! "a\nb" 1)])
    (check-equal? '((0 0 0) (0 0 0) (1 1 1)) (map (lambda (r) (counts b (list r))) (list (cons 2 2) (cons 1 1) (cons 1 2))))
    (check-equal? '(1 1 1) (counts b (list (cons 1 2) (cons 2 2))))))

(test "an empty buffer has no line, word or character, where Emacs 30's count-words raises"
  (editing-test/scene:show! "" 1)
  (test-user:press! "C-c w")
  (check-equal? '("Buffer has 0 lines, 0 words, and 0 characters") (editing-test/scene:take-said!)))

(test "M-= says the region's counts, as Emacs's count-words-region without sentences; with C-u, the buffer's"
  (editing-test/scene:show! "one two\nthree four\n" 1)
  (region! 5 14)
  (test-user:press! "M-=")
  (check-equal? '("Region has 2 lines, 2 words, and 9 characters") (editing-test/scene:take-said!))
  (region! 5 14)
  (test-user:press! "C-u M-=")
  (check-equal? '("Buffer has 2 lines, 4 words, and 19 characters") (editing-test/scene:take-said!))
  (region! 5 9)
  (test-user:press! "M-=")
  (check-equal? '("Region has 1 line, 1 word, and 4 characters") (editing-test/scene:take-said!)))

(test "M-= with no mark says there is no region"
  (editing-test/scene:show! "one two\n" 3)
  (check-equal? '((editing:count-words-region "the mark is not set, so there is no region"))
    (editing-test/scene:press-reports! "M-=")))

(test "count-words counts the region when there is one, and with C-u the buffer's totals too, as Emacs's count-words"
  (editing-test/scene:show! "one two\nthree four\n" 1)
  (region! 5 14)
  (test-user:press! "C-c w")
  (check-equal? '("Region has 2 lines, 2 words, and 9 characters") (editing-test/scene:take-said!))
  (region! 5 14)
  (test-user:press! "C-u C-c w")
  (check-equal? '("Region has 2 lines, 2 words, and 9 characters; buffer in total has 2 lines, 4 words, and 19 characters")
    (editing-test/scene:take-said!))
  (views:set-mark! (view) #f)
  (test-user:press! "C-u C-c w")
  (check-equal? '("Buffer has 2 lines, 4 words, and 19 characters") (editing-test/scene:take-said!)))

(test "the regions of several cursors count together, a line they share once"
  (editing-test/scene:show! "one two\nthree four\n" 1)
  (region! 1 4)
  (views:set-cursor! (views:add-cursor! (view) 8) 8 5)
  (test-user:press! "M-=")
  (check-equal? '("Region has 1 line, 2 words, and 6 characters") (editing-test/scene:take-said!)))

;; Past the last word, M-f moves to the end of the buffer, as Emacs's
;; forward-word does while returning nil, so that move ends no word.
(test "the words counted are the words M-f crosses"
  (let ([b (editing-test/scene:show! prose 1)])
    (let loop ([words 0])
      (if (null? (editing-test/scene:press-reports! "M-f"))
          (loop (let ([c (string-ref prose (- (views:point (view)) 2))]) (if (or (char-alphabetic? c) (char-numeric? c)) (+ words 1) words)))
          (check-equal? (cadr (counts b (whole b))) words)))))

(test "text-size and word-count check their buffer and ranges"
  (let ([b (editing-test/scene:show! "one\n" 1)])
    (for-each
      (lambda (who count)
        (check-raises (editing-test/scene:raised? who "not a buffer") (count 'b '()))
        (for-each
          (lambda (ranges)
            (check-raises (editing-test/scene:raised? who "not a list of ranges in the buffer, in order") (count b ranges)))
          (list (list (cons 3 1)) (list (cons 1 99)) (list (cons 3 4) (cons 1 2)) 'all)))
      '(editing:text-size editing:word-count)
      (list editing:text-size editing:word-count))))
