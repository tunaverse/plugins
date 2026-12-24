#!tuna
(import (tuna) (test) (views) (buffers) (document) (options) (undo) (test-user) (views rows) (views-test page) (views-test text))

(options:set! views:scroll-margin 0 views:wrap-lines #t)

(define page (views-test/page:open 400))

(define whole wrap-whole-length)
(define piece wrap-piece-length)

;; A line's length counts its newline.
(define (line n) (string-append (make-string (- n 1) #\x) "\n"))

(define (pieces n) (quotient (+ n (- piece 1)) piece))

(define (stand-in e side)
  (string->number (test-user:element-attribute (views-test/page:spacer e side) "data-tuna-count")))

;; Each row's element the page is drawn after asking for every row, as
;; its number and how many pieces it holds.
(define (rows-of v)
  (views-test/page:report! page v 1 0 #f
    (cons "top" (vector 0 0.0)) (cons "bottom" (vector 0 0.0)) (cons "ask" (list (cons "rows" (vector 0 1000000)))))
  (let ([e (views-test/page:view-element page v)])
    (assert (= 0 (stand-in e "above") (stand-in e "below")))
    (map (lambda (row)
           (cons (string->number (test-user:element-attribute row "data-tuna-row"))
                 (length (test-user:elements-with row "data-tuna-piece"))))
         (test-user:elements-with e "data-tuna-row"))))

(define (kept v)
  (views-test/page:field (views-test/page:prop (views-test/page:view-element page v) "edits") "kept"))

(define (place v) (views-test/page:prop (views-test/page:view-element page v) "place"))

(define (field alist key) (views-test/page:field alist key))

(test "where lines wrap, a line of wrap-whole-length positions is one row and holds no piece, and a line one position longer is a row a piece of wrap-piece-length"
  (let* ([b (buffers:make (buffers:free-name "whole") (string-append "short\n" (line whole) (line (+ whole 1)) "end\n"))]
         [v (views:make b)] [n (pieces (+ whole 1))])
    (check-equal? (list (cons 0 0) (cons 1 0) (cons 2 n) (cons (+ 2 n) 0) (cons (+ 3 n) 0)) (rows-of v))
    (views:drop! v)
    (buffers:kill! b)))

(test "two views of one buffer count its rows each by its own wrapping: the one that does not wrap has a row a line, each long line cut across"
  (let* ([b (buffers:make (buffers:free-name "two views") (string-append "short\n" (line whole) (line (+ whole 1)) "end\n"))]
         [wrapped (views:make b)] [flat (views:make b)])
    (views:set-option! flat views:wrap-lines #f)
    (let ([rows (rows-of flat)])
      (check-equal? '(0 1 2 3 4) (map car rows))
      (check (and (= 0 (cdr (car rows))) (> (cdr (cadr rows)) 0) (> (cdr (caddr rows)) 0))))
    (check-equal? (+ 4 (pieces (+ whole 1))) (length (apply append (map (lambda (r) (make-list (max 1 (cdr r)) r)) (rows-of wrapped)))))
    (buffers:insert! b 3 "y")
    (check-equal? '(0 1 2 3 4) (map car (rows-of flat)))
    (views:drop! wrapped)
    (views:drop! flat)
    (buffers:kill! b)))

(test "an insert that takes a line past wrap-whole-length cuts it into pieces and a deletion that brings it back makes it one row, and each time the page is told that the rows before the line and after it are kept"
  (let* ([b (buffers:make (buffers:free-name "crossing") (string-append (views-test/text:lines 10) (line whole) (views-test/text:lines 10)))]
         [v (views:make b)] [start (views-test/text:line-start v 11)] [n (pieces (+ whole 1))] [in (quotient whole 2)])
    (check-equal? (cons 10 0) (list-ref (rows-of v) 10))
    (buffers:insert! b (+ start in) "y")
    (check-equal? '#(10 11) (kept v))
    (check-equal? (list (cons 10 n) (cons (+ 10 n) 0)) (list (list-ref (rows-of v) 10) (list-ref (rows-of v) 11)))
    (buffers:insert! b (+ start in) "y")
    (check-equal? (vector (+ 10 (quotient in piece)) 11) (kept v))
    (buffers:replace! b (+ start in) (+ start in 2) "")
    (check-equal? '#(10 11) (kept v))
    (check-equal? (list (cons 10 0) (cons 11 0)) (list (list-ref (rows-of v) 10) (list-ref (rows-of v) 11)))
    (views:drop! v)
    (buffers:kill! b)))

(test "an undo that brings a line back to wrap-whole-length makes it one row again, and a redo cuts it, and each time the page is told that the rows before the line and after it are kept"
  (let* ([b (buffers:make (buffers:free-name "undone") (string-append (views-test/text:lines 10) (line whole) (views-test/text:lines 10)))]
         [v (views:make b)] [start (views-test/text:line-start v 11)] [n (pieces (+ whole 1))])
    (check-equal? (cons 10 0) (list-ref (rows-of v) 10))
    (let ([before (car (undo:history b))] [text (document:text (buffers:document b))])
      (buffers:insert! b (+ start (quotient whole 2)) "y")
      (check-equal? (list (cons 10 n) (cons (+ 10 n) 0)) (list (list-ref (rows-of v) 10) (list-ref (rows-of v) 11)))
      (let ([after (car (undo:history b))])
        (check (not (eqv? before after)))
        (undo:go-to! b before)
        (check-equal? text (document:text (buffers:document b)))
        (check-equal? '#(10 11) (kept v))
        (check-equal? (list (cons 10 0) (cons 11 0)) (list (list-ref (rows-of v) 10) (list-ref (rows-of v) 11)))
        (undo:go-to! b after)))
    (check-equal? '#(10 11) (kept v))
    (check-equal? (list (cons 10 n) (cons (+ 10 n) 0)) (list (list-ref (rows-of v) 10) (list-ref (rows-of v) 11)))
    (views:drop! v)
    (buffers:kill! b)))

(test "a line break put into a cut line leaves two lines each drawn whole, and taking it out cuts the line again"
  (let* ([b (buffers:make (buffers:free-name "split") (string-append "first\n" (line (+ whole 100)) "last\n"))]
         [v (views:make b)] [start (views-test/text:line-start v 2)] [n (pieces (+ whole 100))])
    (check-equal? (list (cons 0 0) (cons 1 n) (cons (+ 1 n) 0) (cons (+ 2 n) 0)) (rows-of v))
    (buffers:insert! b (+ start (quotient whole 2)) "\n")
    (check-equal? '#(1 2) (kept v))
    (check-equal? (list (cons 0 0) (cons 1 0) (cons 2 0) (cons 3 0) (cons 4 0)) (rows-of v))
    (buffers:replace! b (+ start (quotient whole 2)) (+ start (quotient whole 2) 1) "")
    (check-equal? '#(1 2) (kept v))
    (check-equal? (list (cons 0 0) (cons 1 n) (cons (+ 1 n) 0) (cons (+ 2 n) 0)) (rows-of v))
    (views:drop! v)
    (buffers:kill! b)))

(test "a fold inside a line drawn whole leaves it one row, and a fold that joins two such lines makes them one row that is not cut"
  (let* ([b (buffers:make (buffers:free-name "folded") (string-append "first\n" (line (- whole 100)) (line (- whole 100)) "last\n"))]
         [v (views:make b)] [second (views-test/text:line-start v 2)] [third (views-test/text:line-start v 3)])
    (views:fold! v (+ second 100) (+ second (- whole 300)))
    (check-equal? (list (cons 0 0) (cons 1 0) (cons 2 0) (cons 3 0) (cons 4 0)) (rows-of v))
    (views:unfold! v (+ second 100))
    (views:fold! v (- third 10) (+ third 10))
    (check-equal? (list (cons 0 0) (cons 1 0) (cons 2 0) (cons 3 0)) (rows-of v))
    (views:unfold! v (- third 10))
    (check-equal? (list (cons 0 0) (cons 1 0) (cons 2 0) (cons 3 0) (cons 4 0)) (rows-of v))
    (views:drop! v)
    (buffers:kill! b)))

;; The line is the second row, 2,048 positions and so four pieces of
;; 512 where lines do not wrap: the place is given as that row and the
;; share of it past the edge, and where lines do not wrap as the piece
;; at the left edge and the share of that.
(test "turning wrapping off inside a line drawn whole lays at the left edge the piece that holds what stood at the top, and turning it on again lays the line as far above the top"
  (let* ([b (buffers:make (buffers:free-name "switched") (string-append "first\n" (line 2048) "last\n"))] [v (views:make b)])
    (assert (< 2048 whole))
    (views-test/page:view-element page v)
    (views-test/page:report! page v 1 0 #t (cons "top" '#(1 0.53125)) (cons "bottom" '#(1 0.75)))
    (views:set-option! v views:wrap-lines #f)
    (let ([p (place v)])
      (check-equal? (list '#(1 0.0) 1088.0 '#(#(1 2 0.125))) (list (field p "to") (field p "x") (field p "left"))))
    (views-test/page:report! page v 2 0 #t (cons "x" 768) (cons "left" '#(#(1 1 0.5))))
    (views:set-option! v views:wrap-lines #t)
    (let ([p (place v)])
      (check-equal? (list '#(1 0.375) 0.0 '#()) (list (field p "to") (field p "x") (field p "left"))))
    (views:drop! v)
    (buffers:kill! b)))

(test "turning wrapping off inside a cut line lays the same piece at the left edge with the same share of it past the edge, and turning it on lays it at the top again"
  (let* ([b (buffers:make (buffers:free-name "switched cut") (string-append "first\n" (line (+ whole 6000)) "last\n"))] [v (views:make b)])
    (views-test/page:view-element page v)
    (views-test/page:report! page v 1 0 #t (cons "top" '#(5 0.25)) (cons "bottom" '#(11 0.5)))
    (views:set-option! v views:wrap-lines #f)
    (let ([p (place v)])
      (check-equal? (list '#(1 0.0) (+ (* 4 512) 128.0) '#(#(1 4 0.25))) (list (field p "to") (field p "x") (field p "left"))))
    (views-test/page:report! page v 2 0 #t (cons "x" 3328) (cons "left" '#(#(1 6 0.5))))
    (views:set-option! v views:wrap-lines #t)
    (let ([p (place v)])
      (check-equal? (list '#(7 0.5) 0.0 '#()) (list (field p "to") (field p "x") (field p "left"))))
    (views:drop! v)
    (buffers:kill! b)))

;; The page here tells 80 by 20 cells, whose three view lengths hold
;; fewer positions than two lines drawn whole do: so a draw adds two
;; such lines each side.
(define (drawn v)
  (let ([e (views-test/page:view-element page v)])
    (list (stand-in e "above")
          (length (test-user:elements-with e "data-tuna-row"))
          (stand-in e "below"))))

(define (drawn-rows v top lo hi)
  (views-test/page:report! page v 1 0 #f
    (cons "top" (vector top 0.0)) (cons "bottom" (vector top 0.0)) (cons "ask" (list (cons "rows" (vector lo hi)))))
  (drawn v))

(define (whole-lines n) (apply string-append (map (lambda (i) (line whole)) (iota n))))

(test "a page that asks for many rows of lines drawn whole is drawn two such lines past the row at its top edge, each way, and every row that is no such line; asking again from there it is drawn two more each time; where lines do not wrap it is drawn all it asks"
  (let* ([b (buffers:make (buffers:free-name "bounded")
              (string-append (views-test/text:lines 100)
                             (apply string-append (map (lambda (i) (line whole)) (iota 40)))
                             (views-test/text:lines 100)))]
         [v (views:make b)])
    (views-test/page:view-element page v)
    (check-equal? '(0 102 139) (drawn-rows v 0 0 241))
    (check-equal? '(0 102 139) (drawn v))
    (check-equal? '(0 104 137) (drawn-rows v 0 0 241))
    (check-equal? '(118 5 118) (drawn-rows v 120 0 241))
    (check-equal? '(116 9 116) (drawn-rows v 120 0 241))
    (check-equal? '(138 103 0) (drawn-rows v 200 0 241))
    (check-equal? '(100 3 138) (drawn-rows v 100 100 110))
    (check-equal? '(100 5 136) (drawn-rows v 100 100 110))
    (check-equal? '(100 7 134) (drawn-rows v 100 100 110))
    (views:set-option! v views:wrap-lines #f)
    (check-equal? '(0 241 0) (drawn-rows v 0 0 241))
    (views:drop! v)
    (buffers:kill! b)))

(test "the first rows a page is drawn of a buffer of lines drawn whole, before it has told anything, hold two such lines past the first"
  (let* ([b (buffers:make (buffers:free-name "first draw") (apply string-append (map (lambda (i) (line whole)) (iota 100))))]
         [v (views:make b)] [e (views-test/page:element-for-no-client v)])
    (check-equal? 3 (length (test-user:elements-with e "data-tuna-row")))
    (views:drop! v)
    (buffers:kill! b)))

;; The fold joins the first of the eight lines to the last characters of
;; the third: that row counts as the first line, and the two lines whose
;; starts the fold hides count for nothing.
(test "lines cut into pieces, and lines whose start a fold hides, count for nothing against that bound"
  (let* ([b (buffers:make (buffers:free-name "pieces")
              (string-append (views-test/text:lines 10) (line (* 6 whole)) (apply string-append (map (lambda (i) (line whole)) (iota 8)))))]
         [v (views:make b)])
    (views-test/page:view-element page v)
    (check-equal? (list 0 (+ 10 1 2) 7) (drawn-rows v 0 0 100000))
    (views:fold! v (+ (views-test/text:line-start v 12) 10) (- (views-test/text:line-start v 15) 10))
    (check-equal? (list 0 (+ 10 1 1 2) 4) (drawn-rows v 0 0 100000))
    (views:drop! v)
    (buffers:kill! b)))

(test "a page that asked among short lines and asks next from rows far from any it was drawn is drawn two lines drawn whole past the row at its top edge, as a page that asks there first is"
  (let* ([text (string-append (views-test/text:lines 300) (whole-lines 100) (views-test/text:lines 100))]
         [b (buffers:make (buffers:free-name "asked before") text)] [v (views:make b)]
         [fresh (buffers:make (buffers:free-name "asked first") text)] [w (views:make fresh)])
    (views-test/page:view-element page v)
    (views-test/page:view-element page w)
    (check-equal? '(0 100 401) (drawn-rows v 0 0 100))
    (check-equal? '(200 102 199) (drawn-rows v 250 200 500))
    (check-equal? '(200 102 199) (drawn-rows w 250 200 500))
    (check-equal? '(200 104 197) (drawn-rows v 250 200 500))
    (views:drop! v)
    (views:drop! w)
    (buffers:kill! b)
    (buffers:kill! fresh)))

(test "lines drawn whole put by one edit among the rows a page asked for are drawn no further than its ask let, before it asks again and after"
  (let* ([b (buffers:make (buffers:free-name "pasted") (views-test/text:lines 200))] [v (views:make b)])
    (views-test/page:view-element page v)
    (check-equal? '(0 100 101) (drawn-rows v 0 0 100))
    (buffers:insert! b (views-test/text:line-start v 51) (whole-lines 100))
    (check-equal? '(0 53 248) (drawn v))
    (check-equal? '(0 55 246) (drawn-rows v 0 0 152))
    (views:drop! v)
    (buffers:kill! b)))

(test "lines drawn whole that arrive at the end of text a page asked for to its end are drawn no further than its ask let"
  (let* ([b (buffers:make (buffers:free-name "arriving") (views-test/text:lines 50))] [v (views:make b)])
    (views-test/page:view-element page v)
    (check-equal? '(0 51 0) (drawn-rows v 0 0 51))
    (buffers:insert! b (views-test/text:line-start v 51) (whole-lines 100))
    (check-equal? '(0 52 99) (drawn v))
    (views:drop! v)
    (buffers:kill! b)))

(test "a view given another's state is drawn its page's ask no further than that ask let"
  (let* ([b (buffers:make (buffers:free-name "copied") (string-append (views-test/text:lines 100) (whole-lines 40)))]
         [v (views:make b)] [w (views:make b)])
    (views-test/page:view-element page v)
    (check-equal? '(0 102 39) (drawn-rows v 0 0 140))
    (views:copy-state! v w)
    (check-equal? '(0 102 39) (drawn w))
    (views:drop! v)
    (views:drop! w)
    (buffers:kill! b)))
