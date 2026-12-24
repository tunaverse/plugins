#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (document) (options) (test-user) (views-test page) (views-test md))

(options:set! views:scroll-margin 2 views:wrap-lines #f)

(buffers:define-layer matches (priority 1000))
(buffers:define-layer faces (priority -10))
(buffers:define-layer hints)
(buffers:define-layer marks (priority 10))

(define (drawn v) (views-test/page:element-for-no-client v))

(define (attribute e name) (test-user:element-attribute e name))

;; What the page is told of the region: the text of each stretch it
;; colours, and the positions of the line ends it shows.
(define (told v)
  (let ([marks (views-test/page:prop (drawn v) "regions")] [doc (buffers:document (views:buffer v))])
    (if marks
        (list (map (lambda (r) (buffers:text-between doc (vector-ref r 0) (vector-ref r 1)))
                   (vector->list (views-test/page:field marks "text")))
              (vector->list (views-test/page:field marks "ends")))
        '(() ()))))

(define (stretches v)
  (let ([marks (views-test/page:prop (drawn v) "regions")])
    (if marks (views-test/page:field marks "text") '#())))

(define (line-of v e) (document:line (buffers:document (views:buffer v)) (views-test/page:mark-position e)))

(define (faced e)
  (map (lambda (f) (list (attribute f "data-face") (test-user:element-text f)))
       (test-user:elements-with e "data-face")))

(define (at doc line column)
  (let ([chars (document:unit characters)])
    (document:position doc (+ (document:offset doc (document:line-start doc line) chars) column) chars)))

(define (region-of text from-line from-column to-line to-column)
  (let* ([b (buffers:make (buffers:free-name "region") text)] [v (views:make b)] [doc (buffers:document b)])
    (views:set-point! v (at doc to-line to-column))
    (views:set-mark! v (at doc from-line from-column))
    (told v)))

(test "the region is told as one stretch of text over its lines, and the end of every line it goes on past is told, its newline shown, an empty line's too"
  (check-equal? '(("56789\n0123\n\n01234567\n0123456789ab\n01") (11 16 17 26 39))
    (region-of "0123456789\n0123\n\n01234567\n0123456789ab\n0123\n" 1 5 6 2)))

(test "a region that ends where a line starts holds nothing of it but the newline before it, and one that starts at a line's end shows only its newline"
  (check-equal? '(("ab\n") (3)) (region-of "ab\ncd\n" 1 0 2 0))
  (check-equal? '(("\nc") (3)) (region-of "ab\ncd\n" 1 2 2 1))
  (check-equal? '(("bcd") ()) (region-of "abcdef\n" 1 1 1 4)))

(define (linked)
  (buffers:make (buffers:free-name "m")
    (views-test/md:doc '()
      (views-test/md:para '() "Alpha beta gamma.\n")
      (views-test/md:para '() "Al " (views-test/md:link '((href . "https://x")) "beta") " gamma.\n")
      (views-test/md:para '() "Last line.\n"))))

(define (linked-view from to)
  (let ([v (views:make (linked))])
    (views:set-mark! v from)
    (views:set-point! v to)
    v))

(define (second-line v)
  (find (lambda (l) (and (views-test/page:mark-position l) (= 2 (line-of v l)))) (test-user:elements (drawn v) "line")))

(test "the region puts no element in a line: one that starts or ends inside a link is one stretch, and the line is drawn as with no region"
  (let ([plain (test-user:element-text (second-line (views:make (linked))))])
    (for-each
      (lambda (from to)
        (let ([v (linked-view from to)])
          (check-equal? (vector (vector from (views:point v))) (stretches v))
          (check-equal? '() (test-user:elements (drawn v) "region"))
          (check-equal? (list plain 1) (list (test-user:element-text (second-line v)) (length (test-user:elements (second-line v) "md-link"))))))
      '(3 3 27 26) '(40 27 40 28))))

(test "a line the region holds from its start through its newline shows its newline as any other; regions of two cursors that meet are one"
  (let* ([lines (buffers:make (buffers:free-name "lines") "one\ntwo\nthree\nfour\nfive\n")]
         [lv (views:make lines)]
         [doc (buffers:document lines)])
    (views:set-mark! lv (at doc 1 1))
    (views:set-point! lv (at doc 4 2))
    (check-equal? '(4 8 14) (cadr (told lv)))
    (check-equal? '() (test-user:elements (drawn lv) "region-line"))
    (views:set-cursor! (car (views:cursors lv)) (at doc 2 2) (at doc 1 0))
    (views:set-cursor! (views:add-cursor! lv (at doc 3 0)) (at doc 3 0) (at doc 2 2))
    (check-equal? '(("one\ntwo\n") (4 8)) (told lv))))

(test "an atom the region holds whole is marked data-region"
  (let ([pv (views:make (buffers:make (buffers:free-name "pic")
                          (views-test/md:doc '() (views-test/md:para '() "a " (views-test/md:image '((src . "a.png"))) " b\n"))))])
    (views:set-mark! pv 2)
    (views:set-point! pv 7)
    (let ([marked (test-user:elements-with (drawn pv) "data-region")])
      (check-equal? '("4") (map (lambda (n) (number->string (views-test/page:mark-position n))) marked))
      (check-equal? '("node") (map (lambda (n) (attribute n "class")) marked)))))

(test "the region's text holds every layer's spans and cuts none, and those of a layer above priority 0 that it reaches are marked as above-region"
  (let* ([found (buffers:make (buffers:free-name "found") "find the needle here\n")] [fv (views:make found)])
    (buffers:add-span! (buffers:layer found matches) 10 16 '((face . match)))
    (buffers:add-span! (buffers:layer found faces) 1 5 '((face . keyword)))
    (views:set-mark! fv 3)
    (views:set-point! fv 20)
    (let ([e (drawn fv)])
      (check-equal? '(("nd the needle her") ()) (told fv))
      (check-equal? '(("match" "needle")) (faced (car (test-user:elements-with e "data-tuna-above"))))
      (check-equal? '(("keyword" "find") ("match" "needle")) (faced e)))
    (views:set-mark! fv 1)
    (views:set-point! fv 6)
    (let ([e (drawn fv)])
      (check-equal? '(("find ") ()) (told fv))
      (check-equal? '() (test-user:elements-with e "data-tuna-above")))))

(test "the region cuts no span, and each face of a layer above it is marked"
  (let* ([code (buffers:make (buffers:free-name "code") "(define x 1)\n")] [v (views:make code)])
    (buffers:add-span! (buffers:layer code hints) 2 8 '((face . keyword)))
    (buffers:add-span! (buffers:layer code marks) 9 10 '((face . (spell.misspelled variable))))
    (views:set-point! v 5)
    (views:set-mark! v 12)
    (let ([e (drawn v)])
      (check-equal? '(("ine x 1") ()) (told v))
      (check-equal? '(("variable" "x") ("spell.misspelled" "x"))
        (map (lambda (s) (list (attribute s "data-face") (test-user:element-text s))) (test-user:elements-with e "data-tuna-above")))
      (check-equal? '(("keyword" "define")) (filter (lambda (f) (equal? "keyword" (car f))) (faced e))))))

(define (rectangle region-ranges view cursor)
  (let ([p (views:cursor-point cursor)] [m (views:cursor-mark cursor)]
        [doc (buffers:document (views:buffer view))] [chars (document:unit characters)])
    (define (offset q) (document:offset doc q chars))
    (define (line-offset line) (offset (document:line-start doc line)))
    (define (column q) (- (offset q) (line-offset (document:line doc q))))
    (if m
        (let* ([from (min (column p) (column m))] [to (max (column p) (column m))]
               [end (- (document:length doc) 1)] [last (document:line doc end)])
          (define (line-end line) (if (< line last) (- (line-offset (+ line 1)) 1) (offset end)))
          (let loop ([line (document:line doc (max p m))] [acc '()])
            (if (< line (document:line doc (min p m)))
                acc
                (let ([start (line-offset line)])
                  (loop (- line 1)
                        (cons (cons (document:position doc (min (+ start from) (line-end line)) chars)
                                    (document:position doc (min (+ start to) (line-end line)) chars))
                              acc))))))
        (region-ranges view cursor))))

(test "region-ranges advised to give each line its piece between point's and mark's columns draws a rectangle"
  (let* ([box (buffers:make (buffers:free-name "box") "0123456789\n01\n0123456789\n")]
         [bv (views:make box)]
         [doc (buffers:document box)]
         [ov (views:make (buffers:make (buffers:free-name "open-box") "abcdef\nghijkl"))])
    (views:set-mark! bv (at doc 1 2))
    (views:set-point! bv (at doc 3 6))
    (views:set-mark! ov 3)
    (views:set-point! ov 14)
    (advice-add! views:region-ranges rectangle)
    (check-equal? '(("2345" "2345") ()) (told bv))
    (check-equal? '(("cdef" "ijkl") ()) (told ov))
    (advice-remove! views:region-ranges rectangle)
    (check-equal? '(("23456789\n01\n012345") (11 14)) (told bv))))

(test "ranges outside the buffer are reported, and the cursor draws no region"
  (let* ([bv (views:make (buffers:make (buffers:free-name "box") "0123456789\n01\n"))]
         [outside (lambda (region-ranges view cursor) (list (cons 0 1000)))])
    (views:set-mark! bv 3)
    (views:set-point! bv 8)
    (advice-add! views:region-ranges outside)
    (let* ([drawn-pieces #f] [reported (test-runner:reports-during (lambda () (set! drawn-pieces (told bv))))])
      (advice-remove! views:region-ranges outside)
      (check-equal? '(() ()) drawn-pieces)
      (check-equal? 1 (length reported))
      (check-equal? 'views:region-ranges (condition-who (car reported)))
      (check-equal? "not a list of ranges in the buffer" (condition-message (car reported))))))

(test "a line held whole in a view that does not wrap is coloured however long it is"
  (let ([wv (views:make (buffers:make (buffers:free-name "wide") (string-append (make-string 20000 #\x) "\nnext\n")))])
    (views:set-mark! wv 1)
    (views:set-point! wv 20003)
    (check (exists (lambda (t) (> (string-length t) 1000)) (car (told wv))))))
