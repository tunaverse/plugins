(import (tuna) (test) (views) (buffers) (document) (test-user) (views rows) (views-test page) (views-test md) (views-test text))

(define seed 1)

(define (rand n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))

(define (random-text)
  (list->string (map (lambda (i) (string-ref "ab\n" (rand 3))) (iota (rand 5)))))

(define (random-datum depth)
  (case (if (fx= depth 0) (rand 2) (rand 6))
    [(0) (random-text)]
    [(1) (vector 'a '())]
    [(2 3) (cons* 'f '() (random-children (fx- depth 1)))]
    [(4) (cons* 'g '() (random-children (fx- depth 1)))]
    [else (cons* 'w '() (random-children (fx- depth 1)))]))

(define (random-children depth) (map (lambda (i) (random-datum depth)) (iota (rand 5))))

(define (message) (list 'm '() (list 'p '() "first line\nsecond line\nthird")))

(define (random-document)
  (if (fx= (rand 4) 0)
      (document:from-datum (list 'r '() (cons* 't '() (map (lambda (i) (message)) (iota (rand 8))))))
      (document:from-datum (cons* 'r '() (random-children 3)))))

(define (random-edit doc)
  (let ([n (document:length doc)] [datums (if (fx= (rand 3) 0) (list (message)) (random-children 2))])
    (define (removable s)
      (let ([t (document:token doc s)])
        (cond
          [(char? t) 1]
          [(and (document:node? t) (fx= (document:node-start t) s)) (fx- (document:node-end t) s)]
          [else 0])))
    ;; Up to eight siblings from S, so the range takes in newlines and
    ;; whole nodes together.
    (define (span s)
      (let ([end (fx- (document:node-end (document:enclosing doc s)) 1)])
        (let loop ([p s] [k (fx+ 1 (rand 8))])
          (if (or (fx= k 0) (fx>= p end) (fx= (removable p) 0)) (fx- p s) (loop (fx+ p (removable p)) (fx- k 1))))))
    (if (fx<= n 2)
        (values 1 0 datums)
        (let ([s (fx+ 1 (rand (fx- n 2)))])
          (case (rand 5)
            [(0) (values s 0 datums)]
            [(1) (values s (removable s) '())]
            [(2) (values s (span s) '())]
            [(3) (values s (span s) datums)]
            [else (values s (removable s) datums)])))))

;; A node's closing and the next node's opening, as a terminal removes to
;; move its scrollback's boundary, and puts back elsewhere.
(define boundary (document:slice (document:from-datum '(r () (f () "a") (f () "b"))) 3 5))

(define (unbalanced-edit doc)
  (let ([n (document:length doc)])
    (if (fx= (rand 2) 0)
        (let loop ([p (fx+ 1 (rand (fxmax 1 (fx- n 3))))] [tries 0])
          (cond
            [(fx> tries n) #f]
            [(and (fx< (fx+ p 1) (fx- n 1)) (eq? (document:token doc p) 'close)
                  (let ([t (document:token doc (fx+ p 1))]) (and (document:node? t) (not (document:atom? t)))))
             (list p 2 (document:slice doc p p))]
            [else (loop (fx+ 1 (mod p (fxmax 1 (fx- n 2)))) (fx+ tries 1))]))
        (let loop ([p (fx+ 1 (rand (fxmax 1 (fx- n 2))))] [tries 0])
          (cond
            [(fx> tries n) #f]
            [(and (char? (document:token doc p)) (fx> (document:node-start (document:enclosing doc p)) 0)) (list p 0 boundary)]
            [else (loop (fx+ 1 (mod p (fxmax 1 (fx- n 2)))) (fx+ tries 1))])))))

(define (row-start idx doc n wrap?)
  (call-with-values (lambda () (row-index-row-start idx doc n wrap?)) list))

(define (same-counts? idx fresh doc wrap?)
  (and (fx= (row-index-rows idx wrap?) (row-index-rows fresh wrap?))
       (for-all (lambda (p) (fx= (row-index-starts-before idx doc p wrap?) (row-index-starts-before fresh doc p wrap?)))
                (iota (fx+ (document:length doc) 1)))
       (for-all (lambda (n) (equal? (row-start idx doc n wrap?) (row-start fresh doc n wrap?)))
                (iota (row-index-rows fresh wrap?)))))

;; Counted as pieces, a long line counts exactly only in an index read for
;; long lines, so those counts are compared once both are read.
(define (same-rows? idx fresh doc)
  (and (same-counts? idx fresh doc #f)
       (same-counts? (row-index-read idx doc) (row-index-read fresh doc) doc #t)))

(define (long-lines-and-index idx doc a z)
  (call-with-values (lambda () (row-index-long-lines idx doc a z)) list))

(define (long-lines idx doc a z) (car (long-lines-and-index idx doc a z)))

(define (read-between idx doc a z) (cadr (long-lines-and-index idx doc a z)))

(define (random-range doc)
  (let* ([n (document:length doc)] [a (rand n)])
    (values a (+ a (rand (- (+ n 1) a))))))

;; Reading the long lines of part of the text keeps the rows as they were
;; and finds the same lines when read again, there or anywhere.
(define (same? idx fresh doc)
  (let*-values ([(n) (document:length doc)] [(a z) (random-range doc)] [(read-index) (read-between idx doc a z)])
    (and (same-rows? idx fresh doc)
         (same-rows? read-index fresh doc)
         (equal? (long-lines idx doc a z) (long-lines fresh doc a z))
         (equal? (long-lines read-index doc a z) (long-lines fresh doc a z))
         (equal? (long-lines read-index doc 0 n) (long-lines fresh doc 0 n)))))

;; A limit this low makes many of the random lines long.
(define long 4)

(test "the row index after each of many random edits, replacements and edits that move a boundary between two nodes among them, is the index built afresh, with the same long lines, whether its text was unread, read in part or read whole"
  (let ([mismatches '()] [edits 0] [unbalanced 0])
    (do ([d 0 (fx+ d 1)]) ((fx= d 300))
      (let* ([wholes (make-eq-hashtable)]
             [whole? (lambda (n) (hashtable-contains? wholes (document:node-kind n)))]
             [kind-whole? (lambda (k) (hashtable-contains? wholes k))])
        (hashtable-set! wholes 'w #t)
        (let loop ([doc (random-document)] [idx #f] [version 0] [i 0])
          (when (fx< i 20)
            (when (fx= (rand 10) 0)
              (if (hashtable-contains? wholes 'g) (hashtable-delete! wholes 'g) (hashtable-set! wholes 'g #t)))
            (let ([idx (if (or (not idx) (row-index-kinds-changed? idx kind-whole?)) (make-row-index doc version whole? long) idx)])
              (let-values ([(s r piece) (let ([u (and (fx= (rand 4) 0) (unbalanced-edit doc))])
                                          (if u
                                              (begin (set! unbalanced (fx+ unbalanced 1)) (apply values u))
                                              (let-values ([(s r datums) (random-edit doc)]) (values s r (apply document:from-datum datums)))))])
                (let* ([new (document:replace doc s (fx+ s r) piece)])
                  (let-values ([(next before after) (row-index-update idx new (fx+ version 1) s r (document:length piece) (document:slice doc s (fx+ s r)) piece whole?)])
                    (set! edits (fx+ edits 1))
                    (unless (or (pair? mismatches) (same? next (make-row-index new (fx+ version 1) whole? long) new))
                      (set! mismatches (list (document:datums doc) s r (document:datums piece))))
                    (loop new
                          (case (rand 3)
                            [(0) next]
                            [(1) (let-values ([(a z) (random-range new)]) (read-between next new a z))]
                            [else (read-between next new 0 (document:length new))])
                          (fx+ version 1) (fx+ i 1))))))))))
    (check-equal? '() mismatches)
    (check (> edits 5000))
    (check (> unbalanced 500))))

;; Text of the frame's own that an edit puts after a whole node it
;; starts inside is text of the frame's.
(test "an edit that closes a whole node and puts text after it is counted as the index built afresh counts it"
  (let* ([whole? (lambda (n) (eq? (document:node-kind n) 'w))]
         [doc (document:from-datum '(r () (w () "ab")))]
         [piece (document:slice (document:from-datum '(r () (w () "x") "y" (w () "z"))) 2 6)]
         [new (document:replace doc 3 3 piece)])
    (let-values ([(idx before after)
                  (row-index-update (make-row-index doc 0 whole? 512) new 1 3 0 (document:length piece) (document:slice doc 3 3) piece whole?)])
      (check (same? idx (make-row-index new 1 whole? 512) new)))))

;; A line is read only up to a limit past its start before its end is
;; looked up instead, so lines on either side of that limit, and of the
;; index's, are found alike. A line's length counts its newline.
(test "reading a text finds every line longer than the limit that meets the range, of any length and in any characters"
  (let* ([lengths '(3 0 511 512 1023 1024 1025 1026 2100 4000 10 700)]
         [line (lambda (k n) (list->string (map (lambda (i) (if (fx= (mod (+ i k) 7) 0) #\x00e9 #\a)) (iota n))))]
         [text (apply string-append (map (lambda (n k) (string-append (line k n) "\n")) lengths (iota (length lengths))))]
         [doc (document:from-datum (list 'r '() (string-append text (line 0 1500))))]
         [spans (let loop ([ns (append (map (lambda (n) (+ n 1)) lengths) '(1500))] [at 1] [acc '()])
                  (if (null? ns) (reverse acc) (loop (cdr ns) (+ at (car ns)) (cons (cons at (+ at (car ns))) acc))))]
         [long-meeting (lambda (a z) (map car (filter (lambda (s) (and (> (- (cdr s) (car s)) 512) (< (car s) z) (> (cdr s) a))) spans)))])
    (for-each
      (lambda (a z) (check-equal? (long-meeting a z) (long-lines (make-row-index doc 0 (lambda (n) #f) 512) doc a z)))
      (list 1 3000 5000 (- (document:length doc) 2))
      (list (- (document:length doc) 1) 9000 5001 (- (document:length doc) 1)))))

;; Each edit replaces the index's entries over what it touched, so what
;; an edit costs stays the same however many came before it.
(test "an edit costs the row index as much after thousands of edits as after a few"
  (let* ([doc0 (document:from-datum (list 'r '() (apply string-append (map (lambda (i) "a line of text\n") (iota 50)))))]
         [x (document:slice (document:from-datum "x") 0 1)]
         [p (document:line-start doc0 20)])
    (define (typed n)
      (let loop ([i 0] [doc doc0] [idx (make-row-index doc0 0 (lambda (n) #f) 512)])
        (if (= i n)
            (values doc idx)
            (let ([next (document:replace doc p p x)])
              (let-values ([(idx before after) (row-index-update idx next (+ i 1) p 0 1 (document:slice doc p p) x (lambda (n) #f))])
                (loop (+ i 1) next idx))))))
    (define (cost-after n)
      (let-values ([(doc idx) (typed n)])
        (let ([next (document:replace doc p p x)] [removed (document:slice doc p p)])
          (collect)
          (let ([a (+ (bytes-allocated) (bytes-deallocated))])
            (row-index-update idx next (+ n 1) p 0 1 removed x (lambda (n) #f))
            (- (+ (bytes-allocated) (bytes-deallocated)) a)))))
    (check (< (cost-after 3000) (* 2 (cost-after 10))))))

(define (numbered-blocks v)
  (let ([e (views-test/page:element-for-no-client v)])
    (values (views-test/page:total-rows e)
            (map (lambda (x) (string->number (test-user:element-attribute x "data-tuna-row")))
                 (test-user:elements-with e "data-tuna-row")))))

(define (random-md depth)
  (case (rand (if (fx= depth 0) 3 6))
    [(0) (random-text)]
    [(1) (views-test/md:image '())]
    [(2) (apply views-test/md:para '() (map (lambda (i) (case (rand 3) [(0) (random-text)] [(1) (views-test/md:link '() "l")] [else (views-test/md:image '())])) (iota (rand 4))))]
    [(3) (apply views-test/md:grid '() (map (lambda (i) (views-test/md:para '() (random-text))) (iota (rand 3))))]
    [else (apply views-test/md:heading '() (map (lambda (i) (random-md (fx- depth 1))) (iota (rand 3))))]))

(test "a view numbers each block it draws as the row index counts it, each once and in order, and counts what it draws"
  (let ([wrong '()])
    (do ([d 0 (fx+ d 1)]) ((fx= d 60))
      (let* ([b (buffers:make (buffers:free-name "rows") (document:from-datum (apply views-test/md:doc '() (map (lambda (i) (random-md 2)) (iota (rand 5))))))]
             [v (views:make b)])
        (let-values ([(total numbers) (numbered-blocks v)])
          (unless (or (pair? wrong) (equal? numbers (iota total)))
            (set! wrong (list (document:datums (buffers:document b)) total numbers))))
        (views:drop! v)
        (buffers:kill! b)))
    (check-equal? '() wrong)))

(define (kind-whole? n)
  (or (document:atom? n) (let ([k (buffers:kind (document:node-kind n))]) (and k (buffers:kind-whole? k)))))

;; Each row drawn, by the position it starts at and its number.
(define (numbered-by-position v)
  (let ([e (views-test/page:element-for-no-client v)])
    (values
      (map (lambda (x)
             (let ([at (test-user:element-attribute x "data-at")] [line (test-user:element-attribute x "data-line")])
               (cons (if at (string->number at) (views-test/text:line-start v (string->number line)))
                     (string->number (test-user:element-attribute x "data-tuna-row")))))
           (test-user:elements-with e "data-tuna-row"))
      (views-test/page:total-rows e))))

;; A view numbers its rows from 0 at the first it shows, without holes:
;; a row is shown where it meets the narrowing and no fold hides its
;; start, which a fold that starts inside the narrowing does from just
;; past its start to its end; a narrowing that starts inside a row shows
;; that row's part. So each
;; row the view draws has as its number the count of rows shown before
;; the row holding its start, counted here from the rows of the whole
;; buffer drawn with neither, each ending where the row index, tested
;; above against a fresh build, ends it.
(test "under folds and a narrowing anywhere a view numbers each row it draws by the rows it shows before it, without holes"
  (let ([wrong '()])
    (do ([d 0 (fx+ d 1)]) ((fx= d 60))
      (let* ([b (buffers:make (buffers:free-name "rows") (document:from-datum (apply views-test/md:doc '() (map (lambda (i) (random-md 2)) (iota (+ 2 (rand 5)))))))]
             [v (views:make b)]
             [n (document:length (buffers:document b))]
             [starts (let-values ([(rows total) (numbered-by-position v)]) (list-sort < (map car rows)))]
             [idx (make-row-index (buffers:document b) 0 kind-whole? 512)]
             [folds (map (lambda (k) (let* ([a (+ 1 (rand (- n 2)))] [z (+ a 1 (rand (- n a 1)))]) (views:fold! v a z) (cons a z))) (iota 3))]
             [lo (+ 1 (rand (- n 2)))]
             [hi (+ lo (rand (- n lo)))])
        (views:narrow! v lo hi)
        (let*-values ([(rows total) (numbered-by-position v)]
                      [(ends) (map (lambda (s) (let-values ([(kind a z) (row-index-block-at idx (buffers:document b) s)]) (max z (+ s 1)))) starts)]
                      [(shown) (fold-right (lambda (s e acc)
                                             (if (and (or (and (< lo hi) (< s hi) (> e lo)) (= s hi (- n 1)))
                                                      (not (exists (lambda (f) (and (>= (car f) lo) (< (car f) s (cdr f)))) folds)))
                                                 (cons s acc)
                                                 acc))
                                           '() starts ends)])
          (for-each
            (lambda (r)
              (let* ([holding (fold-left (lambda (at s) (if (<= s (car r)) s at)) (car starts) starts)]
                     [want (length (filter (lambda (s) (< s holding)) shown))])
                (when (and (null? wrong) (not (= want (cdr r))))
                  (set! wrong (list (document:datums (buffers:document b)) folds lo hi r want)))))
            rows)
          (unless (or (pair? wrong) (null? rows) (equal? (map cdr rows) (map (lambda (i) (+ i (cdar rows))) (iota (length rows)))))
            (set! wrong (list 'holes rows)))
          (unless (or (pair? wrong) (= total (length shown)))
            (set! wrong (list 'total total (length shown) (document:datums (buffers:document b)) folds lo hi))))
        (views:drop! v)
        (buffers:kill! b)))
    (check-equal? '() wrong)))

;; A whole node's lines are no blocks of the view's, so finding the long
;; lines among the blocks within twice the reach, which each draw looks
;; for to keep its run, costs no walk of them: a node a hundred times
;; longer there, not drawn, costs the draw nothing more.
(define (draw-after-grid-ms paras)
  (let* ([b (buffers:make (buffers:free-name "grid")
              (document:from-datum
                (views-test/md:doc '()
                  (apply views-test/md:grid '() (map (lambda (i) (views-test/md:para '() "x\ny\n")) (iota paras)))
                  (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 100))))))]
         [v (views:make b)]
         [doc (buffers:document b)])
    (views:set-option! v views:wrap-lines #t)
    (views:scroll-to! v (document:line-start doc (- (document:line doc (document:length doc)) 41)) (views:align center))
    (views-test/page:element-for-no-client v)
    (let ([t0 (real-time)])
      (do ([i 0 (+ i 1)]) ((= i 5)) (views:draw v #f))
      (let ([ms (- (real-time) t0)])
        (views:drop! v)
        (buffers:kill! b)
        ms))))

(test "where lines wrap, drawing a view placed after a whole node costs no more for the lines inside the node"
  (let ([small (draw-after-grid-ms 500)] [large (draw-after-grid-ms 50000)])
    (check (< large (* 5 (+ small 5))))))

(test "a file ending in a newline has an empty last line, a block of its own; an empty buffer is one empty line"
  (for-each
    (lambda (text blocks)
      (let* ([b (buffers:make (buffers:free-name "rows") text)] [v (views:make b)])
        (let-values ([(total numbers) (numbered-blocks v)])
          (check-equal? (list blocks (iota blocks)) (list total numbers)))
        (views:drop! v)
        (buffers:kill! b)))
    '("one\ntwo\n" "one\ntwo" "" "\n")
    '(3 2 1 2)))
