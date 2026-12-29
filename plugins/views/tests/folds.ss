#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (hooks) (options) (web) (layout) (editing) (test-user)
        (views-test page) (views-test md) (views-test text))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(define (bounds v) (call-with-values (lambda () (views:bounds v)) list))

(define (drawn-lines v)
  (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
          (test-user:elements (views-test/page:element-for-no-client v) "line")))

(define (line-texts v) (map test-user:element-text (drawn-lines v)))

(define (fold-marks v)
  (map (lambda (f)
         (list (views-test/page:mark-position f)
               (string->number (test-user:element-attribute f "data-to"))
               (test-user:element-text f)))
       (test-user:elements (views-test/page:element-for-no-client v) "fold")))

(define (make-text text) (buffers:make (buffers:free-name "notes") text))

(test "a fold hides its text, drawn as one mark joining the text around it, and a cursor passes over it in one step"
  (let* ([notes (make-text "one three\nfour five six\nseven\n")] [v (views:make notes)] [w (views:make notes)])
    (views:fold! v 4 14)
    (check-equal? '(#t #t #t #f) (map (lambda (p) (views:folded? v p)) '(4 9 14 15)))
    (check-equal? '(14 4 4) (list (views:next-stop v 4) (views:previous-stop v 14) (views:next-stop v 3)))
    (check-equal? '("one…r five six" "seven" "") (line-texts v))
    (check-equal? '((4 14 "…")) (fold-marks v))
    (check (not (views:folded? w 9)))))

(test "a fold follows edits: text typed before it moves it, and text typed at its start stays outside"
  (let* ([notes (make-text "one three\nfour five six\nseven\n")] [v (views:make notes)])
    (views:fold! v 4 14)
    (buffers:replace! notes 1 1 "0 ")
    (check-equal? '(#f #t #t) (map (lambda (p) (views:folded? v p)) '(5 6 16)))
    (buffers:replace! notes 6 6 "x")
    (check-equal? '(#f #t) (map (lambda (p) (views:folded? v p)) '(6 7)))))

(test "a cursor that ends a batch inside a fold opens it"
  (let ([v (views:make (make-text "one three\nfour five six\nseven\n"))])
    (views:fold! v 12 17)
    (views:set-point! v 14)
    (test-user:settle)
    (check (not (views:folded? v 14)))))

(test "unfold! opens every fold holding the position, and a fold goes when its text does"
  (let* ([notes (make-text "0 one three\nfour five six\nseven\n")] [v (views:make notes)])
    (views:fold! v 6 16)
    (views:fold! v 8 10)
    (views:unfold! v 9)
    (check (not (views:folded? v 9)))
    (check (not (views:folded? v 12)))
    (views:fold! v 2 4)
    (buffers:replace! notes 1 6 "")
    (check-equal? '(#f #f) (list (views:folded? v 1) (views:folded? v 2)))))

(test "a narrowed view draws and moves only within its bounds, while other views see all of the buffer"
  (let* ([notes (make-text "x three\nfour five six\nseven\n")] [v (views:make notes)] [w (views:make notes)])
    (views:narrow! v 15 26)
    (check-equal? '(15 26) (bounds v))
    (check-equal? 15 (views:point v))
    (check-equal? '(26 #f 25) (list (views:next-stop v 25) (views:previous-stop v 15) (views:next-stop v 24)))
    (views:set-point! v 2)
    (check-equal? 15 (views:point v))
    (check-equal? '("ive six" "sev") (line-texts v))
    (check-equal? "15" (number->string (views-test/page:mark-position (car (drawn-lines v)))))
    (check-equal? '(0 30) (bounds w))
    (buffers:replace! notes 15 15 "x")
    (buffers:replace! notes 27 27 "y")
    (check-equal? '(15 28) (bounds v))
    (views:widen! v)
    (check-equal? '(0 32) (bounds v))
    (check-raises (test-runner:raised-with 'views:narrow! "the start is after the end") (views:narrow! v 10 5))))

;; A narrowing that starts on a frame's opening or closing holds no
;; block there, so no block is cut, and the blocks are counted from what
;; the narrowing holds.
(test "a view narrowed to a frame that holds no block, after a block, draws, standing for nothing above it"
  (let* ([b (buffers:make (buffers:free-name "frames") (document:from-datum '(r () (f () "ab") (g ()))))]
         [v (views:make b)])
    (views:narrow! v 5 7)
    (let ([e (views-test/page:element-for-no-client v)])
      (check-equal? '() (filter (lambda (x) (equal? "line" (test-user:element-attribute x "class")))
                                (test-user:elements-with e "data-tuna-row")))
      (check-equal? '(() ()) (list (views-test/page:spacer-lines e "above") (views-test/page:spacer-lines e "below"))))
    (views:drop! v)
    (buffers:kill! b)))

(test "a view narrowed to start on a frame's opening counts no block before the narrowing in the stand-in above what it draws"
  (let* ([b (buffers:make (buffers:free-name "frames")
              (document:from-datum (list 'r '() '(f () "ab\n") (cons* 'g '() (map (lambda (i) (format "line ~a\n" i)) (iota 300))))))]
         [v (views:make b)]
         [doc (buffers:document b)]
         [g 6])
    (views:narrow! v g (document:node-end (document:token doc g)))
    (views:place! v (document:line-start doc 290) (views:edge start))
    (let* ([e (views-test/page:element-for-no-client v)]
           [first (string->number (test-user:element-attribute
                                    (find (lambda (x) (equal? "line" (test-user:element-attribute x "class")))
                                          (test-user:elements-with e "data-tuna-row"))
                                    "data-tuna-row"))])
      (check-equal? (list first) (views-test/page:spacer-lines e "above"))
      (check-equal? "288"
        (test-user:element-attribute
          (find (lambda (x) (equal? "line 288" (test-user:element-text x))) (test-user:elements-with e "data-tuna-row"))
          "data-tuna-row")))
    (views:drop! v)
    (buffers:kill! b)))

(test "a fold that ends inside a node's text joins the lines around it"
  (let ([t (views:make (make-text "one\ntwo\nthree\n"))])
    (views:fold! t 3 9)
    (check-equal? '("on…three" "") (line-texts t))))

(test "a fold across nodes stands where the first node it wholly folds was, and a cursor at its start rests there"
  (let ([across (views:make (buffers:make (buffers:free-name "across")
                              (views-test/md:doc '() (views-test/md:para '() "one\ntwo\n") (views-test/md:para '() "three\n")
                                                     (views-test/md:para '() "four\nfive\n"))))])
    (views:fold! across 6 21)
    (check-equal? '("one" "…" "our" "five") (line-texts across))
    (views:set-point! across 6)
    (check-equal? '("one" "…" "our" "five") (line-texts across))
    (check-equal? '((6 21 "…")) (fold-marks across))))

(define (three-paragraphs)
  (buffers:make (buffers:free-name "across")
    (views-test/md:doc '() (views-test/md:para '() "one\ntwo\n") (views-test/md:para '() "three\n")
                           (views-test/md:para '() "four\nfive\n"))))

;; The view as a page is drawn it after asking for rows LO to HI.
(define (asked page v lo hi)
  (views-test/page:report! page v 1 0 #f
    (cons "top" (vector 0 0.0)) (cons "bottom" (vector 0 0.0)) (cons "ask" (list (cons "rows" (vector lo hi)))))
  (views-test/page:view-element page v))

(define (texts-and-marks e)
  (list (map test-user:element-text (test-user:elements-with e "data-tuna-row"))
        (map views-test/page:mark-position (test-user:elements e "fold"))))

(test "a fold's mark stands where the first thing it hides was, whichever rows a page asks for"
  (let* ([page (views-test/page:open 400)] [v (views:make (three-paragraphs))])
    (views:fold! v 6 21)
    (check-equal? '(("one" "…") (6)) (texts-and-marks (asked page v 0 2)))
    (check-equal? '(("…" "our") (6)) (texts-and-marks (asked page v 1 3)))
    (check-equal? '(("our" "five") ()) (texts-and-marks (asked page v 2 4)))))

;; Nothing in such a narrowing is a row but the mark: without it the view
;; would be empty, with no sign of the fold.
(test "a narrowed view that holds only nodes a fold hides whole draws one row, the fold's mark, and counts it"
  (let ([v (views:make (buffers:make (buffers:free-name "hidden")
                         (views-test/md:doc '()
                           (views-test/md:heading '() (views-test/md:image '()) (views-test/md:grid '() (views-test/md:para '())))
                           (views-test/md:heading '() (views-test/md:heading '()))
                           (views-test/md:image '()) (views-test/md:image '())
                           (views-test/md:para '() (views-test/md:image '())))))])
    (views:fold! v 8 17)
    (views:narrow! v 8 11)
    (let ([drawn (views-test/page:element-for-no-client v)])
      (check-equal? '((8 17 "…")) (fold-marks v))
      (check-equal? '(("…") 1 ("0"))
        (list (line-texts v) (views-test/page:total-rows drawn)
              (map (lambda (x) (test-user:element-attribute x "data-tuna-row")) (test-user:elements-with drawn "data-tuna-row")))))))

(test "narrowing and widening number the rows anew, so every page lays the view's place again and it keeps its text"
  (let* ([page (views-test/page:open 400)] [v (views:make (buffers:make (buffers:free-name "lines") (views-test/text:lines 300)))])
    (views-test/page:report! page v 120 0 #t)
    (check-equal? '(new position 120) (views-test/page:placement page v))
    (views:narrow! v (views-test/text:line-start v 101) (views-test/text:line-start v 201))
    (check-equal? '(new position 120) (views-test/page:placement page v))
    (views:widen! v)
    (check-equal? '(new position 120) (views-test/page:placement page v))
    (views:narrow! v (views-test/text:line-start v 131) (views-test/text:line-start v 201))
    (check-equal? '(new top 131) (views-test/page:placement page v))
    (views:widen! v)
    (check-equal? '(new top 131) (views-test/page:placement page v))
    (check-equal? '(same top 131) (views-test/page:placement page v))))

(test "a fold that ends at a node's closing ends its line there, so many hidden nodes draw as many lines as the page wants"
  (let* ([desktop (views-test/page:open 400)]
         [many (buffers:make (buffers:free-name "many")
                 (apply views-test/md:doc '()
                   (map (lambda (i) (views-test/md:para '() (format "head ~a\nbody\nbody\n" i))) (iota 2000))))]
         [v (views:make many)]
         [doc (buffers:document many)])
    (document:for-each-child (document:token doc 0) 1 (- (document:length doc) 1)
      (lambda (child at)
        (let* ([s (document:node-start child)]
               [text (document:text doc (+ s 1) (document:node-end child))]
               [newline (let loop ([i 0]) (if (char=? (string-ref text i) #\newline) i (loop (+ i 1))))])
          (views:fold! v (+ s 1 newline) (- (document:node-end child) 1)))))
    (let ([texts (map test-user:element-text
                   (filter (lambda (l) (equal? "line" (test-user:element-attribute l "class")))
                           (test-user:elements (views-test/page:view-element desktop v) "line")))])
      (let ([n (views-test/page:first-guess)])
        (check-equal? (list 1 (+ 1 (* 3 n)) (+ n 1) '() (list (- 2000 n 1))) (views-test/page:drawn desktop v)))
      (check-equal? "head 1…" (cadr texts))
      (check (not (member "head 1999…" texts))))))

(test "folds-at gives every fold holding a position, ends included, nested or touching; folded? whether any does"
  (let ([nest (views:make (make-text "abcdefghijklmnopqrstuvwxyz\n"))])
    (views:fold! nest 2 20)
    (views:fold! nest 5 10)
    (views:fold! nest 20 24)
    (check-equal? '(() ((2 . 20)) ((2 . 20) (5 . 10)) ((2 . 20) (5 . 10)) ((2 . 20)) ((2 . 20) (20 . 24)) ((20 . 24)) ())
      (map (lambda (p) (list-sort (lambda (a b) (< (car a) (car b))) (views:folds-at nest p))) '(1 2 7 10 15 20 24 25)))
    (check-equal? '(#f #t #t #f) (map (lambda (p) (views:folded? nest p)) '(1 2 22 25)))))

(test "fold-opened is told, after the draw, of the folds a draw opens around a cursor, inner first, with the buffer current"
  (let* ([nest (views:make (make-text "abcdefghijklmnopqrstuvwxyz\n"))]
         [opened '()]
         [entry (lambda (view fold)
                  (when (eq? view nest)
                    (set! opened (cons (list (views:fold-start fold) (views:fold-end fold) (buffers:current)) opened))))])
    (hooks:add! views:fold-opened entry)
    (views:fold! nest 2 20)
    (views:fold! nest 5 10)
    (views:fold! nest 20 24)
    (views:set-point! nest 7)
    (views-test/page:element-for-no-client nest)
    (check-equal? '(() ((20 . 24))) (map (lambda (p) (views:folds-at nest p)) '(7 22)))
    (test-runner:wait-until (lambda () (= 2 (length opened))))
    (check-equal? (list (list 5 10 (views:buffer nest)) (list 2 20 (views:buffer nest))) (reverse opened))
    (set! opened '())
    (views:reveal! nest 20 20)
    (check-equal? '() opened)
    (check-equal? '((20 . 24)) (views:folds-at nest 20))
    (views:reveal! nest 19 21)
    (check-equal? (list (list 20 24 (views:buffer nest))) opened)
    (check-equal? '() (views:folds-at nest 22))
    (set! opened '())
    (views:set-point! nest 1)
    (views:fold! nest 3 8)
    (views:unfold! nest 4)
    (test-user:settle)
    (check-equal? '() opened)
    (hooks:remove! views:fold-opened entry)))

(define (fold-elements v)
  (test-user:elements (views-test/page:element-for-no-client v) "fold"))

(define (folds-drawn v) (map test-user:element-text (fold-elements v)))

(define (fold-list v)
  (map (lambda (f) (list (views:fold-start f) (views:fold-end f) (views:fold-label f) (views:fold-maker f)))
       (list-sort (lambda (a b) (< (views:fold-start a) (views:fold-start b))) (views:folds v))))

(test "a fold's label is drawn as text before its …, set apart from the text around it, and a fold without one is drawn as before"
  (let ([v (views:make (make-text "one {three}\nfour {five} six\n"))])
    (views:fold! v 6 11 "Adds <b>two</b> & more")
    (views:fold! v 19 23)
    (check-equal? '(" Adds <b>two</b> & more … " "…") (folds-drawn v))
    (check-equal? '("Adds <b>two</b> & more") (map test-user:element-text
                                                   (test-user:elements (car (fold-elements v)) "view-fold-label")))
    (check-equal? '() (test-user:elements (car (fold-elements v)) "b"))))

(test "an outer fold's label is the one drawn where folds lie inside it"
  (let ([v (views:make (make-text "abcdefghijklmnopqrstuvwxyz\n"))])
    (views:fold! v 5 20 "outer")
    (views:fold! v 5 10 "inner")
    (views:fold! v 12 14 "deeper")
    (check-equal? '(" outer … ") (folds-drawn v))))

(test "a label stays with its fold through an edit, another buffer shown and left, a copy of the view and a narrowing"
  (let* ([notes (make-text "one three\nfour five six\nseven\n")] [v (views:make notes)] [w (views:make notes)])
    (views:fold! v 4 14 "quiet" 'folds-test)
    (buffers:replace! notes 1 1 "0 ")
    (check-equal? '((6 16 "quiet" folds-test)) (fold-list v))
    (views:set-buffer! v (make-text "other\n"))
    (views:set-buffer! v notes)
    (check-equal? '((6 16 "quiet" folds-test)) (fold-list v))
    (views:copy-state! v w)
    (check-equal? '((6 16 "quiet" folds-test)) (fold-list w))
    (views:narrow! v 1 20)
    (check-equal? '(" quiet … ") (folds-drawn v))
    (views:widen! v)
    (check-equal? '(" quiet … ") (folds-drawn v))))

(test "views:replace-folds! takes some folds out and puts others in at once, and views:unfold! returns what it opened, to put back"
  (let* ([notes (make-text "abcdefghijklmnopqrstuvwxyz\n")] [v (views:make notes)])
    (views:fold! v 2 6 "a" 'maker-one)
    (views:fold! v 8 12 "b" 'maker-two)
    (let ([b (find (lambda (f) (eq? (views:fold-maker f) 'maker-two)) (views:folds v))])
      (views:replace-folds! v (list b) (list (views:make-fold v 14 18 "c" 'maker-two) (views:make-fold v 20 22)))
      (check-equal? '((2 6 "a" maker-one) (14 18 "c" maker-two) (20 22 #f #f)) (fold-list v))
      (views:replace-folds! v '() (list b))
      (check-equal? '((2 6 "a" maker-one) (8 12 "b" maker-two) (14 18 "c" maker-two) (20 22 #f #f)) (fold-list v))
      (let ([opened (views:unfold! v 3)])
        (check-equal? '((2 6 "a" maker-one)) (map (lambda (f) (list (views:fold-start f) (views:fold-end f) (views:fold-label f) (views:fold-maker f))) opened))
        (buffers:replace! notes 1 1 "xx")
        (views:replace-folds! v '() opened)
        (check-equal? '(4 8) (let ([f (car opened)]) (list (views:fold-start f) (views:fold-end f))))
        (check-equal? "a" (views:fold-label (car (views:folds v))))))))

(test "a fold of a buffer the view no longer shows is not put into another"
  (let* ([first (make-text "abcdefghij\n")] [v (views:make first)])
    (views:fold! v 2 6)
    (let ([taken (views:unfold! v 3)])
      (views:set-buffer! v (make-text "klmnopqrst\n"))
      (views:replace-folds! v '() taken)
      (check-equal? '() (views:folds v)))))

;; A page names a press by the marks of the element under it, then the
;; view's.
(define (press! page v fold action)
  (web:post-input! (views-test/page:client page)
    (list (cons "type" "pointer") (cons "action" action) (cons "button" 1) (cons "clicks" 1) (cons "mods" (vector))
          (cons "at" (vector (test-user:element-attribute fold "data-tuna-at")
                             (format "v~a.~a.~a" (views:id v) (views:shown-count v) (buffers:version (views:buffer v)))))))
  (test-user:settle))

(test "a press on a fold's … or label opens the fold, telling views:fold-opened, and leaves point before the text shown"
  (layout:switch-to-buffer (make-text "one {three}\nfour five\n"))
  (let* ([page (views-test/page:open 400)] [v (layout:selected-view)] [opened '()]
         [entry (lambda (view f) (when (eq? view v) (set! opened (cons (views:fold-label f) opened))))])
    (views:fold! v 5 10 "Adds two")
    (hooks:add! views:fold-opened entry)
    (let ([fold (car (test-user:elements (views-test/page:view-element page v) "fold"))])
      (press! page v fold "down")
      (check (views:folded? v 6))
      (press! page v fold "up"))
    (check (not (views:folded? v 6)))
    (check-equal? '("Adds two") opened)
    (check-equal? 5 (views:point v))
    (hooks:remove! views:fold-opened entry)))

(buffers:define-layer hints)

(test "a datum a span draws beside hidden text is hidden with it"
  (let* ([b (make-text "one two three\n")] [v (views:make b)])
    (buffers:set-spans! (buffers:layer b hints) 0 (document:length (buffers:document b))
      (list (list 6 8 '((before . "B"))) (list 9 11 '((after . "A")))))
    (check-equal? "one tBwo thAree" (car (line-texts v)))
    (views:fold! v 5 12)
    (check-equal? "one …ee" (car (line-texts v)))))
