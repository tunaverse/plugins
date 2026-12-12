(import (tuna) (test) (views) (buffers) (document) (test-user) (views rows) (views-test page) (views-test md) (views-test text))

(define seed 1)

(define (rand n)
  (set! seed (mod (+ (* seed 1103515245) 12345) 2147483648))
  (mod (quotient seed 65536) n))

;; Lines long enough to be cut into pieces, where a test asks for them.
(define long-lines? #f)

(define (random-text)
  (if (and long-lines? (fx= (rand 4) 0))
      (string-append (make-string (+ 500 (rand 900)) (string-ref "xy z" (rand 4))) (if (fx= (rand 2) 0) "\n" ""))
      (list->string (map (lambda (i) (string-ref "ab\n" (rand 3))) (iota (rand 5))))))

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

(define (row-start idx doc n count)
  (call-with-values (lambda () (row-index-row-start idx doc n count)) list))

(define (same-counts? idx fresh doc count)
  (and (fx= (row-index-rows idx count) (row-index-rows fresh count))
       (for-all (lambda (p) (fx= (row-index-starts-before idx doc p count) (row-index-starts-before fresh doc p count)))
                (iota (fx+ (document:length doc) 1)))
       (for-all (lambda (n) (equal? (row-start idx doc n count) (row-start fresh doc n count)))
                (iota (row-index-rows fresh count)))))

;; Counted as pieces, a long line counts exactly only in an index read for
;; long lines, so those counts are compared once both are read.
(define (same-rows? idx fresh doc)
  (and (same-counts? idx fresh doc (row-count lines))
       (same-counts? (row-index-read idx doc) (row-index-read fresh doc) doc (row-count pieces))))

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

(define (stand-in-count e side)
  (string->number (test-user:element-attribute (views-test/page:spacer e side) "data-tuna-count")))

;; The view as the page is drawn it after asking for rows LO to HI.
(define (ask-rows! page v lo hi)
  (views-test/page:report! page v 1 0 #f
    (cons "top" (vector 0 0.0)) (cons "bottom" (vector 0 0.0)) (cons "ask" (list (cons "rows" (vector lo hi)))))
  (views-test/page:view-element page v))

(define numbering (views-test/page:open 400))

(test "a view numbers each block it draws as the row index counts it, each once and in order, and counts what it draws"
  (let ([wrong '()])
    (do ([d 0 (fx+ d 1)]) ((fx= d 60))
      (let* ([b (buffers:make (buffers:free-name "rows") (document:from-datum (apply views-test/md:doc '() (map (lambda (i) (random-md 2)) (iota (rand 5))))))]
             [v (views:make b)])
        (let-values ([(total numbers) (numbered-blocks v)])
          (unless (or (pair? wrong) (equal? numbers (iota total)))
            (set! wrong (list (document:datums (buffers:document b)) total numbers)))
          ;; What the stand-ins count is held against what is drawn when
          ;; the view's second half alone is asked for.
          (unless (or (pair? wrong) (< total 2))
            (let* ([half (quotient total 2)] [e (ask-rows! numbering v half total)]
                   [drawn (map (lambda (x) (string->number (test-user:element-attribute x "data-tuna-row")))
                               (test-user:elements-with e "data-tuna-row"))])
              (unless (and (pair? drawn) (= (car drawn) (stand-in-count e "above"))
                           (= total (views-test/page:total-rows e)))
                (set! wrong (list 'half (document:datums (buffers:document b)) total drawn))))))
        (views:drop! v)
        (buffers:kill! b)))
    (check-equal? '() wrong)))

(define (marks element)
  (map (lambda (name) (test-user:element-attribute element name)) '("data-line" "data-at" "data-to")))

;; What a page counts of a drawn view, each with the number the page
;; gives it: a row's element, or each piece of a line whose pieces flow
;; down, numbered on from its line's.
(define (counted-elements e flow?)
  (apply append
    (map (lambda (row)
           (let ([n (string->number (test-user:element-attribute row "data-tuna-row"))]
                 [pieces (test-user:elements-with row "data-tuna-piece")])
             (if (and flow? (pair? pieces))
                 (map (lambda (p)
                        (list (+ n (string->number (test-user:element-attribute p "data-tuna-piece"))) (marks p) (test-user:element-text p)))
                      pieces)
                 (list (list n (marks row) (test-user:element-text row))))))
         (test-user:elements-with e "data-tuna-row"))))

(define (live-folds v n)
  (fold-left (lambda (acc p) (fold-left (lambda (acc f) (if (member f acc) acc (cons f acc))) acc (views:folds-at v p)))
             '() (iota n)))

(define (random-range total)
  (let ([lo (rand total)]) (cons lo (+ lo 1 (rand (- total lo))))))

;; Nothing here says where a row starts: what the view draws for one ask
;; is held against what it draws for another. A draw opens the folds
;; that hold a cursor, so the folds are read after each.
(test "whatever rows a page asks for, under folds and a narrowing, wrapping or not, a view numbers the first row it draws by the rows above it, counts the same rows in all, and draws at each number the row that was there"
  (let ([wrong '()] [page (views-test/page:open 400)])
    (set! long-lines? #t)
    (do ([d 0 (fx+ d 1)]) ((fx= d 1500))
      (set! seed (+ d 1))
      (let* ([b (buffers:make (buffers:free-name "rows") (document:from-datum (apply views-test/md:doc '() (map (lambda (i) (random-md 2)) (iota (+ 2 (rand 5)))))))]
             [v (views:make b)]
             [n (document:length (buffers:document b))]
             [wrap? (even? d)])
        (views:set-option! v views:wrap-lines wrap?)
        (when (> n 2)
          (do ([k 0 (+ k 1)]) ((= k 3))
            (let* ([a (+ 1 (rand (- n 2)))] [z (+ a 1 (rand (- n a 1)))]) (views:fold! v a z)))
          (unless (= (rand 3) 0)
            (let ([lo (+ 1 (rand (- n 2)))]) (views:narrow! v lo (+ lo (rand (- n lo)))))))
        (views-test/page:view-element page v)
        (let* ([folds (live-folds v n)]
               [all (ask-rows! page v 0 100000)]
               [rows (counted-elements all wrap?)]
               [total (+ (stand-in-count all "above") (length rows) (stand-in-count all "below"))])
          (define (note! . what) (set! wrong (cons (cons* 'seed (+ d 1) what) wrong)))
          (if (not (equal? (map car rows) (iota total)))
              (note! 'all (map car rows) total)
              (for-each
                (lambda (range)
                  (let* ([e (ask-rows! page v (car range) (cdr range))]
                         [drawn (counted-elements e wrap?)]
                         [above (stand-in-count e "above")] [below (stand-in-count e "below")])
                    (cond
                      [(not (equal? folds (live-folds v n))) (note! 'folds range)]
                      [(not (equal? (map car drawn) (map (lambda (k) (+ above k)) (iota (length drawn)))))
                       (note! 'numbers range above (map car drawn))]
                      [(not (= total (+ above (length drawn) below))) (note! 'total range total above (length drawn) below)]
                      [(not (for-all (lambda (r) (equal? r (list-ref rows (car r)))) drawn)) (note! 'elements range drawn rows)]
                      [(and (= (cdr range) (+ (car range) 1)) (not (assv (car range) drawn))) (note! 'missing range (map car drawn))])))
                (append (map (lambda (k) (cons k (+ k 1))) (iota total))
                        (if (= total 0) '() (map (lambda (i) (random-range total)) (iota 5)))))))
        (views:drop! v)
        (buffers:kill! b)))
    (set! long-lines? #f)
    (check-equal? 0 (length wrong))
    (check-equal? '() (list-head (reverse wrong) (min 3 (length wrong))))))

;; The rows a view keeps through an edit are held against those of a view
;; given the same folds after it, which counts every row afresh.
(test "after each of many random edits, a view with folds draws the rows and numbers a view counting them afresh does"
  (let ([wrong '()] [page (views-test/page:open 400)])
    (set! long-lines? #t)
    (do ([d 0 (fx+ d 1)]) ((fx= d 150))
      (set! seed (+ d 7001))
      (let* ([b (buffers:make (buffers:free-name "edited") (document:from-datum (apply views-test/md:doc '() (map (lambda (i) (random-md 2)) (iota (+ 4 (rand 9)))))))]
             [v (views:make b)] [wrap? (even? d)])
        (views:set-option! v views:wrap-lines wrap?)
        (let ([n (document:length (buffers:document b))])
          (when (> n 2)
            (do ([k 0 (+ k 1)]) ((= k 6))
              (let* ([a (+ 1 (rand (- n 2)))] [z (+ a 1 (rand (min 12 (- n a 1))))]) (views:fold! v a z)))))
        (ask-rows! page v 0 100000)
        (do ([k 0 (+ k 1)]) ((or (= k 6) (pair? wrong)))
          (let* ([n (document:length (buffers:document b))] [at (+ 1 (rand (max 1 (- n 2))))])
            (guard (e [(and (who-condition? e) (memq (condition-who e) '(buffers:insert! buffers:replace!))) #f])
              (if (= (rand 2) 0)
                  (buffers:insert! b at (random-text))
                  (buffers:replace! b at (min (- n 1) (+ at (rand 3))) ""))))
          (let ([w (views:make b)])
            (views:copy-state! v w)
            (let* ([drawn (lambda (view lo hi)
                            (let ([e (ask-rows! page view lo hi)])
                              (list (stand-in-count e "above") (counted-elements e wrap?) (stand-in-count e "below"))))]
                   [all (drawn w 0 100000)]
                   [total (+ (car all) (length (cadr all)) (caddr all))])
              (for-each
                (lambda (range)
                  (let ([kept (drawn v (car range) (cdr range))] [fresh (drawn w (car range) (cdr range))])
                    (unless (or (pair? wrong) (equal? kept fresh))
                      (set! wrong (list 'seed (+ d 7001) 'edit k range kept fresh)))))
                (cons (cons 0 100000) (append (map (lambda (k) (cons k (+ k 1))) (iota total))
                                              (if (= total 0) '() (map (lambda (i) (random-range total)) (iota 3)))))))
            (views:drop! w)))
        (views:drop! v)
        (buffers:kill! b)))
    (set! long-lines? #f)
    (check-equal? '() wrong)))

(define (numbers e)
  (map (lambda (x) (string->number (test-user:element-attribute x "data-tuna-row"))) (test-user:elements-with e "data-tuna-row")))

(define (count-from first n) (map (lambda (i) (+ first i)) (iota n)))

(define (text-end v) (- (document:length (buffers:document (views:buffer v))) 1))

;; No display lays out more than 1,024 rows in a view's height, and a
;; view keeps views:drawn-screens view heights drawn beyond each edge.
(test "a page that asks for every row of a large buffer is drawn those from where its ask starts that views:drawn-screens view heights beyond each edge could hold"
  (let* ([page (views-test/page:open 400)] [v (views:make (buffers:make (buffers:free-name "large") (views-test/text:lines 20000)))])
    (views:set-option! v views:drawn-screens 1/2)
    (let ([e (ask-rows! page v 100 20001)])
      (check-equal? (list 100 (count-from 100 2048) (- 20001 2148))
        (list (stand-in-count e "above") (numbers e) (stand-in-count e "below"))))))

(test "a page that asks for some pieces of a line cut into many is drawn those"
  (let* ([page (views-test/page:open 400)] [v (views:make (buffers:make (buffers:free-name "one line") (make-string 100000 #\x)))])
    (views:set-option! v views:wrap-lines #t)
    (check-equal? (count-from 0 80) (map car (counted-elements (views-test/page:view-element page v) #t)))
    (check-equal? (count-from 120 30) (map car (counted-elements (ask-rows! page v 120 150) #t)))))

(test "a page at the end of a buffer that grows, and does not ask again, is drawn no more than twice the rows it asked for"
  (let* ([page (views-test/page:open 400)] [v (views:make (buffers:make (buffers:free-name "growing") (views-test/text:lines 1000)))])
    (check-equal? (count-from 960 41) (numbers (ask-rows! page v 960 1001)))
    (buffers:insert! (views:buffer v) (text-end v) (views-test/text:lines 10000))
    (let ([e (views-test/page:view-element page v)])
      (check-equal? (list 960 (count-from 960 82) (- 11001 1042))
        (list (stand-in-count e "above") (numbers e) (stand-in-count e "below"))))))

(define (kept page v)
  (cdr (assoc "kept" (views-test/page:prop (views-test/page:view-element page v) "edits"))))

(test "an edit that splits a line keeps the rows before it and those after its second half, and one at the empty last line the rows before that"
  (let* ([page (views-test/page:open 400)] [v (views:make (buffers:make (buffers:free-name "split") (views-test/text:lines 100)))])
    (views-test/page:view-element page v)
    (buffers:insert! (views:buffer v) (+ (views-test/text:line-start v 50) 3) "\n")
    (check-equal? '#(49 51) (kept page v))
    (buffers:insert! (views:buffer v) (text-end v) "x")
    (check-equal? '#(101 0) (kept page v))))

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
    (views:place! v (document:line-start doc (- (document:line doc (document:length doc)) 41)) (views:edge center))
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
