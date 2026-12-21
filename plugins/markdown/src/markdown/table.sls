(library (markdown table)
  (export table-line? separator-line? row-edge? column-at aligned-table cell-after cell-before row-after with-blank-row
          with-blank-column without-column with-column-moved with-column-alignment transposed-table sorted-table converted-lines
          blank-table)
  (import (chezscheme))

  (define (blank? c) (or (char=? c #\space) (char=? c #\tab)))

  (define (skip-blanks s i)
    (if (and (fx< i (string-length s)) (blank? (string-ref s i))) (skip-blanks s (fx+ i 1)) i))

  (define (trim-end s start end)
    (if (and (fx> end start) (blank? (string-ref s (fx- end 1)))) (trim-end s start (fx- end 1)) end))

  (define (blank-from? s i) (fx= (skip-blanks s i) (string-length s)))

  (define (char-at s i) (and (fx>= i 0) (fx< i (string-length s)) (string-ref s i)))

  (define (table-line? s)
    (eqv? (char-at s (skip-blanks s 0)) #\|))

  ;; markdown-mode's markdown-table-hline-regexp, which motion, sorting
  ;; and transposing read.
  (define (separator-line? s)
    (let ([i (skip-blanks s 0)])
      (and (eqv? (char-at s i) #\|) (memv (char-at s (fx+ i 1)) '(#\- #\:)) #t)))

  ;; markdown-mode's markdown--is-delimiter-row, which aligning reads.
  (define (delimiter-row? s)
    (let ([i (skip-blanks s 0)])
      (and (eqv? (char-at s i) #\|)
           (memv (char-at s (skip-blanks s (fx+ i 1))) '(#\- #\:))
           (for-all (lambda (c) (memv c '(#\| #\- #\: #\space #\tab))) (string->list s)))))

  (define (row-edge? s offset)
    (or (blank-from? s offset) (for-all blank? (string->list (substring s 0 offset)))))

  ;; markdown-mode's align keeps a pipe in inline code inside its cell;
  ;; every command here splits cells that way, so motion agrees with it.
  (define (code-ranges s)
    (let ([n (string-length s)])
      (define (run-end i) (if (eqv? (char-at s i) #\`) (run-end (fx+ i 1)) i))
      (define (closing from size)
        (let loop ([i from])
          (cond
            [(fx>= i n) #f]
            [(char=? (string-ref s i) #\`)
             (let ([e (run-end i)]) (if (fx= (fx- e i) size) e (loop e)))]
            [else (loop (fx+ i 1))])))
      (let loop ([i 0] [acc '()])
        (cond
          [(fx>= i n) (reverse acc)]
          [(and (char=? (string-ref s i) #\`) (not (eqv? (char-at s (fx- i 1)) #\\)))
           (let* ([e (run-end i)] [close (closing e (fx- e i))])
             (if close (loop close (cons (cons i close) acc)) (loop e acc)))]
          [else (loop (fx+ i 1) acc)]))))

  (define (pipes s)
    (let ([codes (code-ranges s)])
      (let loop ([i (fx- (string-length s) 1)] [acc '()])
        (if (fx< i 0)
            acc
            (loop (fx- i 1)
                  (if (and (char=? (string-ref s i) #\|) (not (eqv? (char-at s (fx- i 1)) #\\))
                           (not (exists (lambda (r) (and (fx< (car r) i) (fx< i (cdr r)))) codes)))
                      (cons i acc)
                      acc))))))

  (define (column-at s offset) (length (filter (lambda (q) (fx< q offset)) (pipes s))))

  (define (goto-column s n on-delim?)
    (if (fx<= n 0)
        0
        (let* ([ps (pipes s)] [found (if (fx<= n (length ps)) (list-ref ps (fx- n 1)) (and (pair? ps) (car (last-pair ps))))]
               [after (if found (fx+ found 1) 0)])
          (cond
            [on-delim? (fxmax 0 (fx- after 1))]
            [(eqv? (char-at s after) #\space) (fx+ after 1)]
            [else after]))))

  (define (row-cells s)
    (let ([n (string-length s)])
      (let loop ([ps (pipes s)] [cur 0] [acc '()])
        (cond
          [(pair? ps)
           (let ([q (car ps)])
             (loop (cdr ps) (skip-blanks s (fx+ q 1))
                   (if (for-all blank? (string->list (substring s 0 q))) acc (cons (substring s cur (trim-end s cur q)) acc))))]
          [(fx< cur n) (reverse (cons (substring s cur n) acc))]
          [else (reverse acc)]))))

  (define (alignments spec)
    (if (not spec)
        '()
        (let* ([n (string-length spec)]
               [bars (filter (lambda (i) (char=? (string-ref spec i) #\|)) (iota n))]
               [pieces (let loop ([bars bars] [start 0] [acc '()])
                         (if (null? bars)
                             (reverse (if (fx< (skip-blanks spec start) n) (cons (substring spec (skip-blanks spec start) n) acc) acc))
                             (let ([q (car bars)])
                               (loop (cdr bars) (skip-blanks spec (fx+ q 1))
                                     (if (fx= (skip-blanks spec 0) q) acc (cons (substring spec start (trim-end spec start q)) acc))))))])
          (map (lambda (p)
                 (let* ([k (string-length p)] [left? (and (fx> k 0) (char=? (string-ref p 0) #\:))]
                        [right? (and (fx> k 0) (char=? (string-ref p (fx- k 1)) #\:))])
                   (cond [(and left? right? (fx> k 1)) 'center] [left? 'left] [right? 'right] [else #f])))
               pieces))))

  (define (padded cell width right?)
    (let ([pad (make-string (fxmax 0 (fx- width (string-length cell))) #\space)])
      (string-append " " (if right? (string-append pad cell) (string-append cell pad)) " ")))

  (define (join strings between)
    (if (null? strings)
        ""
        (fold-left (lambda (acc s) (string-append acc between s)) (car strings) (cdr strings))))

  (define (nth-or xs i default) (if (fx< i (length xs)) (list-ref xs i) default))

  (define (header-count lines)
    (let loop ([lines lines] [previous #f])
      (cond
        [(null? lines) #f]
        [(delimiter-row? (car lines)) (and previous (length (row-cells previous)))]
        [else (loop (cdr lines) (car lines))])))

  ;; Widths count code points: Tuna has no display width, which
  ;; markdown-mode's markdown-table-align counts. The delimiter row takes
  ;; the header's cell count, where markdown-mode's takes the widest row's,
  ;; since GitHub stops reading a table whose counts differ.
  (define (aligned lines)
    (let* ([indent (substring (car lines) 0 (skip-blanks (car lines) 0))]
           [spec (find delimiter-row? lines)]
           [rows (map row-cells (filter (lambda (l) (not (delimiter-row? l))) lines))])
      (if (null? rows)
          (values lines "Empty table")
          (let* ([count (apply max (map length rows))]
                 [widths (map (lambda (i) (apply max 1 (map (lambda (r) (string-length (nth-or r i ""))) rows))) (iota count))]
                 [rule-count (let ([h (header-count lines)]) (if (and h (fx> h 0)) h count))]
                 [fmts (alignments spec)]
                 [rule (string-append indent "|"
                         (apply string-append
                           (map (lambda (w i)
                                  (let ([dashes (make-string w #\-)])
                                    (case (nth-or fmts i #f)
                                      [(left) (string-append ":" dashes "-|")]
                                      [(right) (string-append "-" dashes ":|")]
                                      [(center) (string-append ":" dashes ":|")]
                                      [else (string-append "-" dashes "-|")])))
                                (list-head widths rule-count) (iota rule-count))))])
            (values
              (map (lambda (l)
                     (if (delimiter-row? l)
                         rule
                         (let ([cells (row-cells l)])
                           (string-append indent "|"
                             (join (map (lambda (cell i)
                                          (let ([w (list-ref widths i)] [fmt (nth-or fmts i #f)])
                                            (padded (if (eq? fmt 'center)
                                                        (string-append (make-string (fxquotient (fx- w (string-length cell)) 2) #\space) cell)
                                                        cell)
                                                    w (eq? fmt 'right))))
                                        cells (iota (length cells)))
                                   "|")
                             "|"))))
                   lines)
              #f)))))

  (define (in-place lines) (map cons (iota (length lines)) lines))

  ;; The row stays and point goes back to its column, as markdown-mode's
  ;; markdown-table-save-cell restores it around the align.
  (define (align-lines lines line offset)
    (let ([column (column-at (list-ref lines line) offset)])
      (let-values ([(new message) (aligned lines)])
        (values new line (goto-column (list-ref new line) column #f) message))))

  (define (aligned-table lines line offset)
    (let-values ([(new line offset message) (align-lines lines line offset)])
      (values (in-place new) line offset message)))

  (define (maybe-align lines line offset align?)
    (if align? (align-lines lines line offset) (values lines line offset #f)))

  ;; As markdown-mode's markdown-table-blank-line, a data row's blank copy
  ;; drops its indentation.
  (define (blank-row s)
    (let ([i (skip-blanks s 0)])
      (if (and (eqv? (char-at s i) #\|) (eqv? (char-at s (fx+ i 1)) #\-))
          (list->string (map (lambda (c) (if (memv c '(#\| #\+)) #\| #\space)) (string->list s)))
          (let* ([first (let loop ([k 0]) (if (char=? (string-ref s k) #\|) k (loop (fx+ k 1))))]
                 [later (filter (lambda (q) (fx> q first)) (pipes s))])
            (string-append "|"
              (join (let loop ([ps later] [cur (fx+ first 1)])
                      (if (null? ps) '() (cons (make-string (fx- (car ps) cur) #\space) (loop (cdr ps) (fx+ (car ps) 1)))))
                    "|")
              "|")))))

  (define (after-first-pipe s)
    (let loop ([k 0])
      (if (char=? (string-ref s k) #\|)
          (if (eqv? (char-at s (fx+ k 1)) #\space) (fx+ k 2) (fx+ k 1))
          (loop (fx+ k 1)))))

  (define (with-row-at rows index text)
    (append (list-head rows index) (list (cons #f text)) (list-tail rows index)))

  (define (with-blank-row lines line below?)
    (let* ([new (blank-row (list-ref lines line))] [at (if below? (fx+ line 1) line)])
      (values (with-row-at (in-place lines) at new) at (after-first-pipe new) #f)))

  (define (all-pipes lines)
    (apply append (map (lambda (l i) (map (lambda (q) (cons i q)) (pipes l))) lines (iota (length lines)))))

  (define (before? a b) (or (fx< (car a) (car b)) (and (fx= (car a) (car b)) (fx< (cdr a) (cdr b)))))

  ;; A pipe at a line's start matches markdown-mode's search from point;
  ;; any other must follow point by a character.
  (define (pipe-after lines line offset)
    (find (lambda (p) (or (fx> (car p) line)
                          (and (fx= (car p) line) (or (fx> (cdr p) offset) (fx= (cdr p) offset 0)))))
          (all-pipes lines)))

  ;; markdown-mode's markdown-table-forward-cell. Its search for the next
  ;; row's first pipe matches only one at a line's start, so in an indented
  ;; table it adds a row; here it goes to the next row as in any table.
  (define (cell-after lines line offset align?)
    (let-values ([(lines line offset message) (maybe-align lines line offset align?)])
      (define (add-below l) (with-blank-row lines l #t))
      (define (moved l o) (values (in-place lines) l (if (eqv? (char-at (list-ref lines l) o) #\space) (fx+ o 1) o) #f))
      (if message
          (values (in-place lines) line offset message)
          (let* ([s (list-ref lines line)]
                 [offset (if (separator-line? s) (string-length s) offset)]
                 [first (pipe-after lines line offset)])
            (if (not first)
                (add-below line)
                (let* ([l (car first)] [o (fx+ (cdr first) 1)]
                       [next (if (blank-from? (list-ref lines l) o)
                                 (let ([p (find (lambda (p) (fx> (car p) l)) (all-pipes lines))]) (and p (cons (car p) (fx+ (cdr p) 1))))
                                 (cons l o))])
                  (if (not next)
                      (add-below l)
                      (let ([l (car next)] [o (cdr next)])
                        (if (memv (char-at (list-ref lines l) o) '(#\- #\:))
                            (let ([data (find (lambda (k)
                                                (and (fx> k l)
                                                     (let* ([t (list-ref lines k)] [i (skip-blanks t 0)])
                                                       (and (eqv? (char-at t i) #\|) (not (memv (char-at t (fx+ i 1)) '(#\- #\:)))))))
                                              (iota (length lines)))])
                              (if data
                                  (moved data (fx+ (skip-blanks (list-ref lines data) 0) 1))
                                  (add-below (fx- l 1))))
                            (moved l o))))))))))

  ;; markdown-mode's markdown-table-backward-cell: each search lands
  ;; before the pipe it finds, so from a row's first cell it takes one
  ;; search more, past the end of the row above.
  (define (cell-before lines line offset align?)
    (let-values ([(lines line offset message) (maybe-align lines line offset align?)])
      (if message
          (values (in-place lines) line offset message)
          (let loop ([line line] [offset (if (separator-line? (list-ref lines line)) 0 offset)])
            (define (search l o)
              (let ([found (filter (lambda (p) (before? (cons (car p) (cdr p)) (cons l o))) (all-pipes lines))])
                (and (pair? found)
                     (let ([p (car (last-pair found))])
                       (cons (car p) (fxmax 0 (fx- (cdr p) 1)))))))
            (define (fail at) (values (in-place lines) (car at) (cdr at) "Cannot move to previous table cell"))
            (let ([first (search line offset)])
              (if (not first)
                  (fail (cons line offset))
                  (let ([second (if (fx= (cdr first) 0) (search (car first) 0) first)])
                    (if (not second)
                        (fail first)
                        (let ([third (search (car second) (cdr second))])
                          (if (not third)
                              (fail second)
                              (let* ([t (list-ref lines (car third))]
                                     [q (if (and (fx= (cdr third) 0) (eqv? (char-at t 0) #\|)) 0 (fx+ (cdr third) 1))]
                                     [o (if (eqv? (char-at t (fx+ q 1)) #\space) (fx+ q 2) (fx+ q 1))])
                                (if (separator-line? t)
                                    (loop (car third) 0)
                                    (values (in-place lines) (car third) o #f)))))))))))))

  (define (row-after lines line offset align?)
    (let-values ([(lines line offset message) (maybe-align lines line offset align?)])
      (if message
          (values (in-place lines) line offset message)
          (let* ([column (column-at (list-ref lines line) offset)]
                 [stays? (and (fx< (fx+ line 1) (length lines)) (not (separator-line? (list-ref lines (fx+ line 1)))))]
                 [rows (if stays? (in-place lines) (with-row-at (in-place lines) (fx+ line 1) (blank-row (list-ref lines line))))]
                 [t (cdr (list-ref rows (fx+ line 1)))]
                 [o (let back ([o (goto-column t column #f)])
                      (if (and (fx> o 0) (not (char=? (string-ref t (fx- o 1)) #\|))) (back (fx- o 1)) o))])
            (values rows (fx+ line 1) (if (eqv? (char-at t o) #\space) (fx+ o 1) o) #f)))))

  (define (finish lines line offset align?)
    (let-values ([(lines line offset message) (maybe-align lines line offset align?)])
      (values (in-place lines) line offset message)))

  (define (with-blank-column lines line offset align?)
    (let* ([raw (column-at (list-ref lines line) offset)] [column (fxmax 1 raw)]
           [new (map
                  (lambda (s)
                    (let ([at (goto-column s column #t)])
                      (string-append (substring s 0 at) (if (separator-line? s) "|---" "|   ") (substring s at (string-length s)))))
                  lines)])
      (finish new line (goto-column (list-ref new line) raw #f) align?)))

  (define (pipes-after s at) (filter (lambda (q) (fx> q at)) (pipes s)))

  ;; As markdown-ts-mode's markdown-ts-table-align-column, the column's
  ;; delimiter cell is written at least five characters wide, and a column
  ;; the delimiter row lacks is left as it is.
  (define (with-column-alignment lines line offset align align?)
    (let ([column (column-at (list-ref lines line) offset)] [k (find-index delimiter-row? lines)])
      (if (not (and k (fx>= column 1)))
          (values (in-place lines) line offset #f)
          (let* ([s (list-ref lines k)] [ps (pipes s)])
            (if (fx< (length ps) (fx+ column 1))
                (values (in-place lines) line offset #f)
                (let* ([a (fx+ (list-ref ps (fx- column 1)) 1)] [z (list-ref ps column)]
                       [width (fxmax 5 (fx- (trim-end s a z) (skip-blanks s a)))]
                       [dashes (lambda (n) (make-string n #\-))]
                       [cell (case align
                               [(left) (string-append ":" (dashes (fx- width 1)))]
                               [(right) (string-append (dashes (fx- width 1)) ":")]
                               [(center) (string-append ":" (dashes (fx- width 2)) ":")]
                               [else (dashes width)])]
                       [new (string-append (substring s 0 a) cell (substring s z (string-length s)))])
                  (finish (append (list-head lines k) (cons new (list-tail lines (fx+ k 1)))) line offset align?)))))))

  (define (find-index ok? xs)
    (let loop ([xs xs] [i 0]) (cond [(null? xs) #f] [(ok? (car xs)) i] [else (loop (cdr xs) (fx+ i 1))])))

  (define (without-column lines line offset align?)
    (let* ([column (column-at (list-ref lines line) offset)]
           [new (map
                  (lambda (s)
                    (let* ([at (goto-column s column #t)] [next (pipes-after s at)])
                      (if (and (eqv? (char-at s at) #\|) (pair? next) (fx> (car next) (fx+ at 1)))
                          (string-append (substring s 0 at) (substring s (car next) (string-length s)))
                          s)))
                  lines)])
      (finish new line (goto-column (list-ref new line) (fxmax 1 (fx- column 1)) #f) align?)))

  (define (with-column-moved lines line offset left? align?)
    (let* ([s (list-ref lines line)] [column (column-at s offset)])
      (cond
        [(and left? (fx= column 1))
         (values (in-place lines) line offset "Cannot move column further left")]
        [(and (not left?) (fx= (length (filter (lambda (q) (fx>= q offset)) (pipes s))) 1))
         (values (in-place lines) line offset "Cannot move column further right")]
        [else
         (let ([new (map
                      (lambda (s)
                        (let* ([at (goto-column s (if left? (fx- column 1) column) #t)] [next (pipes-after s at)])
                          (if (and (eqv? (char-at s at) #\|) (pair? next) (pair? (cdr next)))
                              (let ([b (car next)] [c (cadr next)])
                                (string-append (substring s 0 at) "|" (substring s (fx+ b 1) c) "|" (substring s (fx+ at 1) b)
                                               (substring s c (string-length s))))
                              s)))
                      lines)])
           (finish new line (goto-column (list-ref new line) (if left? (fx- column 1) (fx+ column 1)) #f) align?))])))

  (define (data-line? s)
    (let ([i (skip-blanks s 0)])
      (and (eqv? (char-at s i) #\|) (not (memv (char-at s (fx+ i 1)) '(#\- #\:))))))

  ;; markdown-mode drops every line its hline pattern matches, such as
  ;; |-1|2|, and keeps as many columns as the first row has cells, so a
  ;; longer row loses cells; here only delimiter rows go, and every cell
  ;; of the widest row stays.
  (define (transposed-table lines line offset align?)
    (let* ([row? (lambda (l) (and (not (delimiter-row? l)) (pair? (row-cells l))))]
           [rows (map row-cells (filter row? lines))]
           [data-index (let loop ([k 0] [count 0])
                         (cond
                           [(fx= k (length lines)) count]
                           [(row? (list-ref lines k))
                            (if (fx>= k line) (fx+ count 1) (loop (fx+ k 1) (fx+ count 1)))]
                           [else (loop (fx+ k 1) count)]))]
           [column (column-at (list-ref lines line) offset)]
           [columns (fold-left (lambda (m r) (fxmax m (length r))) 0 rows)]
           [indent (substring (car lines) 0 (skip-blanks (car lines) 0))]
           [new (map (lambda (i)
                       (string-append (if (fx= i 0) indent "") "| " (join (map (lambda (r) (nth-or r i "")) rows) " | ") " |"))
                     (iota columns))])
      (if (null? new)
          (values '() 0 0 (and align? "Empty table"))
          (let* ([target (fxmax 0 (fxmin (fx- column 1) (fx- (length new) 1)))]
                 [o (goto-column (list-ref new target) data-index #f)])
            (let-values ([(new target o message) (maybe-align new target o align?)])
              (values (map (lambda (t) (cons #f t)) new) target o message))))))

  ;; Emacs's string-to-number: the longest leading decimal number, else 0.
  (define (leading-number s)
    (let* ([n (string-length s)] [digits (lambda (i) (let loop ([i i]) (if (and (fx< i n) (char-numeric? (string-ref s i))) (loop (fx+ i 1)) i)))]
           [a (skip-blanks s 0)]
           [b (if (memv (char-at s a) '(#\+ #\-)) (fx+ a 1) a)]
           [c (digits b)]
           [d (if (eqv? (char-at s c) #\.) (digits (fx+ c 1)) c)]
           [mantissa? (or (fx> c b) (fx> d (fx+ c 1)))]
           [e (if (and mantissa? (memv (char-at s d) '(#\e #\E)))
                  (let* ([f (if (memv (char-at s (fx+ d 1)) '(#\+ #\-)) (fx+ d 2) (fx+ d 1))] [g (digits f)])
                    (if (fx> g f) g d))
                  d)])
      (if mantissa?
          (or (string->number (let ([t (substring s a e)]) (if (char=? (string-ref t (fx- (string-length t) 1)) #\.) (substring t 0 (fx- (string-length t) 1)) t)))
              0)
          0)))

  ;; The cell is trimmed before HIDDEN's characters leave it, as
  ;; markdown-mode trims it before removing its markup.
  (define (cell-text s column hidden)
    (let* ([at (goto-column s column #f)]
           [open (let back ([o at]) (if (and (fx> o 0) (not (char=? (string-ref s (fx- o 1)) #\|))) (back (fx- o 1)) o))]
           [end (let ([next (pipes-after s (fx- open 1))]) (if (pair? next) (car next) (string-length s)))])
      (if (fx> open 0)
          (let* ([a (skip-blanks s open)] [z (trim-end s a (fxmax a end))])
            (list->string
              (map (lambda (i) (string-ref s i))
                   (filter (lambda (i) (not (exists (lambda (r) (and (fx<= (car r) i) (fx< i (cdr r)))) hidden)))
                           (map (lambda (k) (fx+ a k)) (iota (fx- z a)))))))
          "")))

  ;; markdown-mode's markdown-table-sort-lines over lines FIRST to LAST:
  ;; the first is a row whatever it holds, later rows are data lines, and
  ;; the lines between stay; a stable sort, reversed with equal rows in
  ;; their order, as sort-subr sorts.
  (define (sorted-table lines first last column type hidden)
    (let* ([records (cons first (filter (lambda (k) (data-line? (list-ref lines k))) (map (lambda (k) (fx+ k first 1)) (iota (fxmax 0 (fx- last first 1))))))]
           [key (lambda (k)
                  (if (memv type '(#\n #\N))
                      (leading-number (cell-text (list-ref lines k) column '()))
                      (cell-text (list-ref lines k) column (list-ref hidden k))))]
           [less? (if (memv type '(#\n #\N)) < string<?)]
           [sorted (list-sort (if (memv type '(#\A #\N))
                                  (lambda (a b) (less? (key b) (key a)))
                                  (lambda (a b) (less? (key a) (key b))))
                              records)]
           [moved (map cons records sorted)])
      (values (map (lambda (k t) (cons k (let ([m (assv k moved)]) (if m (list-ref lines (cdr m)) t)))) (iota (length lines)) lines)
              first 0 #f)))

  ;; Point ends after the first line's opening pipe and blank, but at the
  ;; line's start for CSV, as markdown-mode's begin marker moves with each
  ;; replacement there but not with an insertion.
  (define (converted-lines lines separator)
    (define (pieces s matches)
      (let* ([n (string-length s)] [lead (if (pair? separator) (let loop ([i 0]) (if (eqv? (char-at s i) #\space) (loop (fx+ i 1)) i)) 0)])
        (if (and (fx= lead n) (or (pair? separator) (eq? separator 'tab)))
            "|"
            (let loop ([ms (filter (lambda (m) (fx>= (car m) lead)) matches)] [cur lead] [acc "| "])
              (cond
                [(null? ms) (string-append acc (substring s cur n))]
                [(fx= (cdar ms) n) (string-append acc (substring s cur (caar ms)) "|")]
                [else (loop (cdr ms) (cdar ms) (string-append acc (substring s cur (caar ms)) "| "))])))))
    (define (blank-matches s count)
      (let ([n (string-length s)] [lead (let loop ([i 0]) (if (eqv? (char-at s i) #\space) (loop (fx+ i 1)) i))])
        (let loop ([i lead] [acc '()])
          (cond
            [(fx>= i n) (reverse acc)]
            [(blank? (string-ref s i))
             (let* ([spaces-end (let sp ([j i]) (if (eqv? (char-at s j) #\space) (sp (fx+ j 1)) j))])
               (if (eqv? (char-at s spaces-end) #\tab)
                   (let ([e (let sp ([j (fx+ spaces-end 1)]) (if (eqv? (char-at s j) #\space) (sp (fx+ j 1)) j))])
                     (loop e (cons (cons i e) acc)))
                   (if (fx>= (fx- spaces-end i) count)
                       (loop spaces-end (cons (cons i spaces-end) acc))
                       (loop (fx+ i 1) acc))))]
            [else (loop (fx+ i 1) acc)]))))
    (define (blank-line s count)
      (let* ([n (string-length s)] [lead (let loop ([i 0]) (if (eqv? (char-at s i) #\space) (loop (fx+ i 1)) i))])
        (if (fx= lead n)
            "|"
            (let loop ([ms (blank-matches s count)] [cur lead] [acc "| "])
              (cond
                [(null? ms) (string-append acc (substring s cur n) "|")]
                [(fx= (cdar ms) n) (string-append acc (substring s cur (caar ms)) "|")]
                [else (loop (cdr ms) (cdar ms) (string-append acc (substring s cur (caar ms)) "| "))])))))
    (define (csv-line s last?)
      (let ([n (string-length s)])
        (let loop ([i 0] [acc "| "])
          (cond
            [(and (blank-from? s i) (not (and last? (fx= i n)))) (string-append acc " |")]
            [(fx>= i n) acc]
            [(let ([q (skip-blanks s i)])
               (and (eqv? (char-at s q) #\")
                    (let ([close (let find ([j (fx+ q 1)]) (cond [(fx>= j n) #f] [(char=? (string-ref s j) #\") j] [else (find (fx+ j 1))]))])
                      (and close (cons (substring s (fx+ q 1) close) (fx+ close 1))))))
             => (lambda (quoted)
                  (let ([i (cdr quoted)] [acc (string-append acc (car quoted))])
                    (loop i (if (eqv? (char-at s i) #\") (string-append acc "\"") acc))))]
            [(not (char=? (string-ref s i) #\,))
             (let ([e (let find ([j i]) (if (and (fx< j n) (not (char=? (string-ref s j) #\,))) (find (fx+ j 1)) j))])
               (loop e (string-append acc (substring s i e))))]
            [else (loop (fx+ i 1) (string-append acc " | "))]))))
    (let ([count (length lines)])
      (values
        (map (lambda (s k)
               (cond
                 [(eq? separator 'csv) (csv-line s (fx= k (fx- count 1)))]
                 [(eq? separator 'tab)
                  (pieces s (filter values (map (lambda (i) (and (char=? (string-ref s i) #\tab) (cons i (fx+ i 1)))) (iota (string-length s)))))]
                 [(fixnum? separator) (blank-line s separator)]
                 [else (pieces s (list-ref separator k))]))
             lines (iota count))
        0
        (if (eq? separator 'csv) 0 2))))

  (define (blank-table rows columns align indent)
    (let ([row (string-append indent "|" (apply string-append (make-list columns "   |")))]
          [rule (string-append indent "|"
                  (apply string-append
                    (make-list columns
                      (string-append (cond [(string=? align "l") ":--"] [(string=? align "r") "--:"] [(string=? align "c") ":-:"] [else "---"])
                                     "|"))))])
      (if (fx> rows 1)
          (cons row (cons rule (make-list (fx- rows 1) row)))
          (make-list rows row)))))
