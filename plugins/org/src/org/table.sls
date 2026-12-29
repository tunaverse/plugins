(library (org table)
  (export next-cell previous-cell next-row)
  (import (chezscheme) (org-syntax) (unicode-width))

  (define-record-type row
    (sealed #t)
    (fields node indent cells))

  (define (read-row s node)
    (let* ([a (org-start node)]
           [bar (let loop ([i a]) (if (char=? (string-ref s i) #\|) i (loop (fx+ i 1))))]
           [indent (substring s a bar)])
      (cond
        [(eq? (org-property node 'type) 'rule)
         (let loop ([i bar])
           (when (fx< i (org-end node))
             (unless (memv (string-ref s i) '(#\| #\- #\+ #\space #\tab #\return #\newline))
               (error 'org:table "Text in a table rule"))
             (loop (fx+ i 1))))
         (make-row node indent #f)]
        [else
         (make-row node indent
           (vector-map (lambda (cell)
                         (let ([v (org-part cell 'value)]) (substring s (org-start v) (org-end v))))
                       (org-children node)))])))

  (define (number-cell? s)
    (let ([n (string-length s)])
      (let loop ([i (if (and (fx> n 0) (memv (string-ref s 0) '(#\+ #\-))) 1 0)] [digit? #f] [dot? #f])
        (cond
          [(fx= i n) digit?]
          [(char-numeric? (string-ref s i)) (loop (fx+ i 1) #t dot?)]
          [(and (not dot?) (char=? (string-ref s i) #\.)) (loop (fx+ i 1) digit? #t)]
          [else (and digit? (fx= (fx+ i 1) n) (char=? (string-ref s i) #\%))]))))

  (define (display-width s start tab-width)
    (let loop ([i 0] [a 0] [column start])
      (cond
        [(fx= i (string-length s)) (fx+ (fx- column start) (string-width s a i))]
        [(char=? (string-ref s i) #\tab)
         (let ([at (fx+ column (string-width s a i))])
           (loop (fx+ i 1) (fx+ i 1) (fx+ at (fx- tab-width (fxmod at tab-width)))))]
        [else (loop (fx+ i 1) a column)])))

  (define (columns rows count tab-width)
    (let ([widths (make-vector count 1)] [styles (make-vector count #f)] [offset 2])
      ;; A tab in the next field depends on the aligned width of all
      ;; earlier columns, not the original positions of the bars.
      (do ([i 0 (fx+ i 1)]) ((fx= i count))
        (let ([balance 0] [width 1])
          (vector-for-each
            (lambda (row)
              (let ([cells (row-cells row)])
                (when (and cells (fx< i (vector-length cells)))
                  (let ([s (vector-ref cells i)] [start (fx+ offset (display-width (row-indent row) 0 tab-width))])
                    (set! width (fxmax width (display-width s start tab-width)))
                    (case s
                      [("<r>") (vector-set! styles i 'right)]
                      [("<l>") (vector-set! styles i 'left)]
                      [("<c>") (vector-set! styles i 'center)]
                      [("") (void)]
                      [else (set! balance (fx+ balance (if (number-cell? s) 1 -1)))])))))
            rows)
          (unless (vector-ref styles i) (vector-set! styles i (if (fx>= balance 0) 'right 'left)))
          (vector-set! widths i width)
          (set! offset (fx+ offset width 3))))
      (values widths styles)))

  (define (cell-index row p)
    (let* ([node (row-node row)] [cells (org-children node)] [n (vector-length cells)])
      (cond
        [(not (row-cells row)) #f]
        [(fx<= p (fx+ (org-start node) (string-length (row-indent row)))) -1]
        [else (let loop ([i 0])
                (if (or (fx= i n) (fx<= p (org-end (vector-ref cells i)))) i (loop (fx+ i 1))))])))

  (define (align text table positions tab-width emit! action)
    (define rows
      (list->vector (map (lambda (n) (read-row text n))
                          (filter (lambda (n) (eq? (org-kind n) 'table-row)) (vector->list (org-children table))))))
    (define size (vector-length rows))
    (define count (fold-left (lambda (n r) (if (row-cells r) (fxmax n (vector-length (row-cells r))) n)) 1 (vector->list rows)))
    (define added (make-vector size #f))
    (define starts (make-eq-hashtable))
    (define out (open-output-string))
    (define start (org-start (row-node (vector-ref rows 0))))
    (define from start)
    (define offset 0)
    (define (put s) (put-string out s) (set! offset (fx+ offset (string-length s))))
    ;; Replacing even one whole row merges cursors in different cells.
    ;; Keep the values and bars in place, replacing only the gaps.
    (define (keep a z)
      (let ([pending (get-output-string out)])
        (unless (string=? (substring text from a) pending) (emit! from a pending))
        (set! from z)
        (set! offset (fx+ offset (fx- z a)))))
    (define (row i) (vector-ref rows i))
    (define (add i)
      (or (vector-ref added i)
          (let ([r (make-row #f (row-indent (row i)) '#())]) (vector-set! added i r) r)))
    (define (target p)
      (let* ([i (let loop ([i 0])
                  (if (or (fx= (fx+ i 1) size) (fx< p (org-start (row-node (row (fx+ i 1)))))) i (loop (fx+ i 1))))]
             [r (row i)] [col (cell-index r p)] [next (fx+ i 1)])
        (case action
          [(back)
           (cond
             [(and col (fx> col 0)) (cons r (fx- col 1))]
             [else (let loop ([j (fx- i 1)])
                     (cond [(fx< j 0) (error 'org:previous-cell "No previous table field")]
                           [(row-cells (row j)) (cons (row j) (fx- count 1))]
                           [else (loop (fx- j 1))]))])]
          [(down)
           (cons (if (and (fx< next size) (row-cells (row next))) (row next) (add i))
                 (if col (fxmin (fx- count 1) (fxmax 0 col)) 0))]
          [else
           (cond
             [(and col (fx< (fx+ col 1) count)) (cons r (fx+ col 1))]
             [(and col (fx= (vector-length (row-cells r)) 0)) (cons r 0)]
             [else (let loop ([j next])
                     (cond [(fx= j size) (cons (add i) 0)]
                           [(row-cells (row j)) (cons (row j) 0)]
                           [else (loop (fx+ j 1))]))])])))
    (define targets (map target positions))
    (define (write-row r widths styles)
      (let* ([cells (row-cells r)] [places (make-vector count)] [node (row-node r)]
             [original (and node (org-children node))])
        (cond
          [node (keep (org-start node) (fx+ (org-start node) (string-length (row-indent r)) 1))]
          [else (put (row-indent r)) (put "|")])
        (do ([i 0 (fx+ i 1)] [start (fx+ 2 (display-width (row-indent r) 0 tab-width)) (fx+ start (vector-ref widths i) 3)])
            ((fx= i count))
          (let ([width (vector-ref widths i)])
            (cond
              [cells
               (let* ([s (if (fx< i (vector-length cells)) (vector-ref cells i) "")]
                      [space (fx- width (display-width s start tab-width))]
                      [pad (case (vector-ref styles i) [(right) space] [(center) (fxquotient space 2)] [else 0])]
                      [left (if (and (fx> pad 0) (memv #\tab (string->list s))) (fx- pad (fxmod pad tab-width)) pad)])
                 (put " ")
                 (vector-set! places i offset)
                 (put (make-string left #\space))
                 (when (fx> (string-length s) 0)
                   (let ([value (org-part (vector-ref original i) 'value)])
                     (keep (org-start value) (org-end value))))
                 (put (make-string (fx- space left) #\space))
                 (put " ")
                 (let ([bar (and original (fx< i (vector-length original)) (org-end (vector-ref original i)))])
                   (if (and bar (fx< bar (org-end node)) (char=? (string-ref text bar) #\|))
                       (keep bar (fx+ bar 1))
                       (put "|"))))]
              [else
               (put (make-string (fx+ width 2) #\-))
               (put (if (fx= (fx+ i 1) count) "|" "+"))])))
        (eq-hashtable-set! starts r places)))
    (let-values ([(widths styles) (columns rows count tab-width)])
      (do ([i 0 (fx+ i 1)]) ((fx= i size))
        (let* ([r (row i)] [end (org-end (row-node r))] [extra (vector-ref added i)]
               [newline? (char=? (string-ref text (fx- end 1)) #\newline)]
               [newline (if (and newline? (fx>= end 2) (char=? (string-ref text (fx- end 2)) #\return)) "\r\n" "\n")])
          (write-row r widths styles)
          (when newline? (keep (fx- end (string-length newline)) end))
          (when extra
            (unless newline? (put newline))
            (write-row extra widths styles)
            (put newline))))
      (let ([end (org-end (row-node (row (fx- size 1))))]) (keep end end))
      (values start (map (lambda (t) (vector-ref (eq-hashtable-ref starts (car t) #f) (cdr t))) targets))))

  (define (next-cell text table positions tab-width emit!) (align text table positions tab-width emit! 'forward))
  (define (previous-cell text table positions tab-width emit!) (align text table positions tab-width emit! 'back))
  (define (next-row text table positions tab-width emit!) (align text table positions tab-width emit! 'down)))
