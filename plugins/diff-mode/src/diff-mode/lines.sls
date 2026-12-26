(library (diff-mode lines)
  (export prefix? at-index?

          parse-header header-old-start header-old-count header-new-start header-new-count header-tail

          line-kind piece-kinds paint-line)
  (import (chezscheme))

  (define (at-index? s i text)
    (let ([k (string-length text)])
      (and (fx<= (fx+ i k) (string-length s))
           (let loop ([j 0]) (or (fx= j k) (and (char=? (string-ref s (fx+ i j)) (string-ref text j)) (loop (fx+ j 1))))))))

  (define (prefix? prefix s) (at-index? s 0 prefix))

  (define-record-type header
    (sealed #t)
    (fields old-start old-count new-start new-count tail))

  (define (digits s i)
    (let loop ([j i] [v 0])
      (if (and (fx< j (string-length s)) (char<=? #\0 (string-ref s j) #\9))
          (loop (fx+ j 1) (+ (* v 10) (fx- (char->integer (string-ref s j)) 48)))
          (values (and (fx> j i) v) j))))

  (define (range s i)
    (let-values ([(start j) (digits s i)])
      (cond
        [(not start) (values #f #f i)]
        [(and (fx< j (string-length s)) (char=? (string-ref s j) #\,))
         (let-values ([(count k) (digits s (fx+ j 1))])
           (if count (values start count k) (values #f #f i)))]
        [else (values start #f j)])))

  (define (parse-header line)
    (and (prefix? "@@ -" line)
         (let-values ([(old-start old-count i) (range line 4)])
           (and old-start (at-index? line i " +")
                (let-values ([(new-start new-count j) (range line (fx+ i 2))])
                  (and new-start (at-index? line j " @@")
                       (make-header old-start old-count new-start new-count (fx+ j 3))))))))

  (define file-header-prefixes
    '("diff " "index " "--- " "+++ " "old mode " "new mode " "new file mode " "deleted file mode " "similarity index "
      "dissimilarity index " "rename from " "rename to " "copy from " "copy to " "Binary files " "Index: " "==="))

  ;; old and new count the lines the open hunk still holds, c is the
  ;; line's first character or #f, and text returns the line, which most
  ;; lines are read without. A hunk header's kind is its parsed header.
  (define (line-kind old new c text)
    (cond
      [(and (eqv? c #\@) (parse-header (text)))
       => (lambda (h) (values h (or (header-old-count h) 1) (or (header-new-count h) 1)))]
      [(and (or (fx> old 0) (fx> new 0)) (memv c '(#f #\space)))
       (values 'context (fxmax 0 (fx- old 1)) (fxmax 0 (fx- new 1)))]
      [(and (fx> old 0) (eqv? c #\-)) (values 'minus (fx- old 1) new)]
      [(and (fx> new 0) (eqv? c #\+)) (values 'plus old (fx- new 1))]
      [(eqv? c #\\) (values 'no-newline old new)]
      [else
       (let ([t (text)])
         (values (if (exists (lambda (p) (prefix? p t)) file-header-prefixes) 'file-header 'header) 0 0))]))

  ;; A piece of a diff, as a message quotes one, may have no hunk header or
  ;; wrong counts, so its signs are read whatever the counts say. The
  ;; counts still tell a removed line that starts "-- " from a file's
  ;; header, except before a hunk header, where counts too large would
  ;; take the next file's header into the hunk.
  (define (piece-kinds lines)
    (let loop ([lines lines] [old 0] [new 0] [kinds '()])
      (if (null? lines)
          (reverse kinds)
          (let* ([line (car lines)] [rest (cdr lines)] [c (and (fx> (string-length line) 0) (string-ref line 0))])
            (cond
              [(and (prefix? "--- " line) (pair? rest) (prefix? "+++ " (car rest)) (pair? (cdr rest)) (prefix? "@@" (cadr rest)))
               (loop (cdr rest) 0 0 (cons* 'file-header 'file-header kinds))]
              [(and (fx= old 0) (fx= new 0) (or (prefix? "--- " line) (prefix? "+++ " line)))
               (loop rest 0 0 (cons 'file-header kinds))]
              [(eqv? c #\-) (loop rest (fxmax 0 (fx- old 1)) new (cons 'minus kinds))]
              [(eqv? c #\+) (loop rest old (fxmax 0 (fx- new 1)) (cons 'plus kinds))]
              [(memv c '(#f #\space)) (loop rest (fxmax 0 (fx- old 1)) (fxmax 0 (fx- new 1)) (cons 'context kinds))]
              [(and (prefix? "@@" line) (not (parse-header line))) (loop rest 0 0 (cons 'hunk-header kinds))]
              [else
               (let-values ([(kind old new) (line-kind old new c (lambda () line))])
                 (loop rest old new (cons kind kinds)))])))))

  ;; Calls span! with the start, end and kind of each part of a line:
  ;; a hunk header's line is split where the function it names starts, at
  ;; the position of that column.
  (define (paint-line kind start end position span!)
    (if (header? kind)
        (let ([tail (position (header-tail kind))])
          (span! start tail 'hunk-header)
          (span! tail end 'function))
        (span! start end kind))))
