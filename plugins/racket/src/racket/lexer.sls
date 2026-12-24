(library (racket lexer)
  (export lex read-lexeme)
  (import (chezscheme))

  (define (delimiter? c)
    (case c
      [(#\( #\) #\[ #\] #\{ #\} #\" #\, #\' #\` #\;) #t]
      [else (char-whitespace? c)]))

  (define (octal-digit? c) (char<=? #\0 c #\7))

  (define (hex-digit? c)
    (or (char<=? #\0 c #\9) (char<=? #\a c #\f) (char<=? #\A c #\F)))

  (define (open-char? c) (memv c '(#\( #\[ #\{)))

  ;; Text being edited is often broken, so text the reader refuses still
  ;; becomes lexemes and nothing raises.
  (define (read-lexeme s i)
    (unless (string? s)
      (assertion-violation 'read-lexeme "not a string" s))
    (unless (and (fixnum? i) (fx<= 0 i (string-length s)))
      (assertion-violation 'read-lexeme "not a position in the string" i))
    (scan s (string-length s) i))

  (define (scan s n i)

    (define (at i) (string-ref s i))

    (define (is? i c) (and (fx< i n) (char=? (at i) c)))

    (define (letters-end i)
      (if (and (fx< i n) (char-alphabetic? (at i))) (letters-end (fx+ i 1)) i))

    ;; A symbol goes on through a character after \ and through |...|,
    ;; delimiters included.
    (define (symbol-end i)
      (cond
        [(fx= i n) (values n #f)]
        [(char=? (at i) #\\)
         (if (fx= (fx+ i 1) n) (values n #t) (symbol-end (fx+ i 2)))]
        [(char=? (at i) #\|)
         (let bar ([j (fx+ i 1)])
           (cond
             [(fx= j n) (values n #t)]
             [(char=? (at j) #\|) (symbol-end (fx+ j 1))]
             [else (bar (fx+ j 1))]))]
        [(delimiter? (at i)) (values i #f)]
        [else (symbol-end (fx+ i 1))]))

    (define (atom start from)
      (let-values ([(end open-ended?) (symbol-end from)])
        (values 'atom start end open-ended?)))

    (define (string-lexeme start mark)
      (let loop ([j (fx+ mark 1)])
        (cond
          [(fx>= j n) (values 'string start n #t)]
          [(char=? (at j) #\") (values 'string start (fx+ j 1) #f)]
          [(char=? (at j) #\\) (loop (fx+ j 2))]
          [else (loop (fx+ j 1))])))

    (define (line-end i)
      (if (or (fx= i n) (char=? (at i) #\newline)) i (line-end (fx+ i 1))))

    ;; A #! comment goes on to the next line after a \ at its line's end.
    (define (script-comment start)
      (let loop ([i start])
        (let ([end (line-end i)])
          (if (and (fx< end n) (char=? (at (fx- end 1)) #\\))
              (loop (fx+ end 1))
              (values 'line-comment start end #t)))))

    (define (block-comment start)
      (let loop ([j (fx+ start 2)] [depth 0])
        (cond
          [(fx>= (fx+ j 1) n) (values 'block-comment start n #t)]
          [(and (char=? (at j) #\|) (char=? (at (fx+ j 1)) #\#))
           (if (fx= depth 0)
               (values 'block-comment start (fx+ j 2) #f)
               (loop (fx+ j 2) (fx- depth 1)))]
          [(and (char=? (at j) #\#) (char=? (at (fx+ j 1)) #\|))
           (loop (fx+ j 2) (fx+ depth 1))]
          [else (loop (fx+ j 1) depth)])))

    ;; #<<END takes the lines after it as a string, up to a line that is
    ;; END alone.
    (define (here-string start)
      (let* ([name-end (line-end (fx+ start 3))]
             [terminator (substring s (fx+ start 3) name-end)])
        (cond
          [(fx= name-end n) (values 'string start n #t)]
          [(fx= (string-length terminator) 0) (values 'atom start name-end #f)]
          [else
           (let loop ([from (fx+ name-end 1)])
             (let ([end (line-end from)])
               (cond
                 [(string=? (substring s from end) terminator) (values 'string start end #f)]
                 [(fx= end n) (values 'string start n #t)]
                 [else (loop (fx+ end 1))])))])))

    (define (character start k)
      (define (digits i count digit?)
        (if (and (fx< i n) (fx> count 0) (digit? (at i))) (digits (fx+ i 1) (fx- count 1) digit?) i))
      (if (fx= k n)
          (values 'atom start n #t)
          (let ([c (at k)])
            (values 'atom start
              (cond
                [(and (char<=? #\0 c #\3) (fx< (fx+ k 2) n) (octal-digit? (at (fx+ k 1))) (octal-digit? (at (fx+ k 2))))
                 (fx+ k 3)]
                [(and (memv c '(#\u #\U)) (fx< (fx+ k 1) n) (hex-digit? (at (fx+ k 1))))
                 (digits (fx+ k 1) (if (char=? c #\u) 4 8) hex-digit?)]
                [(and (char-alphabetic? c) (fx< (fx+ k 1) n) (char-alphabetic? (at (fx+ k 1))))
                 (letters-end k)]
                [else (fx+ k 1)])
              #f))))

    (define (named start)
      (let* ([letters (letters-end (fx+ start 1))]
             [digits (let loop ([i letters]) (if (and (fx< i n) (char<=? #\0 (at i) #\9)) (loop (fx+ i 1)) i))]
             [word (string-downcase (substring s (fx+ start 1) letters))])
        (cond
          [(and (member word '("rx" "px")) (is? letters #\")) (string-lexeme start letters)]
          [(and (member word '("rx" "px")) (is? letters #\#) (is? (fx+ letters 1) #\"))
           (string-lexeme start (fx+ letters 1))]
          [(and (member word '("hash" "hasheq" "hasheqv" "hashalw" "s")) (fx< letters n) (open-char? (at letters)))
           (values 'open start (fx+ letters 1) #f)]
          [(and (member word '("fl" "fx")) (fx< digits n) (open-char? (at digits)))
           (values 'open start (fx+ digits 1) #f)]
          [(and (string=? word "lang") (is? letters #\space)) (atom start (fx+ letters 1))]
          ;; The datum after #cs or #ci needs no blank before it.
          [(and (fx>= (string-length word) 2) (member (substring word 0 2) '("cs" "ci")))
           (values 'prefix start (fx+ start 3) #f)]
          [else (atom start (fx+ start 1))])))

    (define (hash start)
      (let ([j (fx+ start 1)])
        (if (fx= j n)
            (values 'atom start n #f)
            (case (at j)
              [(#\( #\[ #\{) (values 'open start (fx+ j 1) #f)]
              [(#\|) (block-comment start)]
              [(#\;)
               (let-values ([(end open-ended?) (datum-end (fx+ j 1) (fx+ j 1))])
                 (values 'datum-comment start end open-ended?))]
              [(#\\) (character start (fx+ j 1))]
              [(#\' #\` #\&) (values 'prefix start (fx+ j 1) #f)]
              [(#\,) (values 'prefix start (if (is? (fx+ j 1) #\@) (fx+ j 2) (fx+ j 1)) #f)]
              [(#\!)
               (if (or (is? (fx+ j 1) #\space) (is? (fx+ j 1) #\/))
                   (script-comment start)
                   (atom start (fx+ j 1)))]
              [(#\<) (if (is? (fx+ j 1) #\<) (here-string start) (atom start j))]
              [(#\") (string-lexeme start j)]
              [(#\: #\%) (atom start (fx+ j 1))]
              [else
               (if (char<=? #\0 (at j) #\9)
                   (let ([k (let loop ([k j]) (if (and (fx< k n) (char<=? #\0 (at k) #\9)) (loop (fx+ k 1)) k))])
                     (cond
                       [(and (fx< k n) (open-char? (at k))) (values 'open start (fx+ k 1) #f)]
                       [(is? k #\=) (values 'prefix start (fx+ k 1) #f)]
                       [(is? k #\#) (values 'atom start (fx+ k 1) #f)]
                       [else (atom start k)]))
                   (named start))]))))

    ;; The reader skips comments and other datum comments before the
    ;; datum a #; skips, and that datum's prefixes with it.
    (define (datum-end i last-end)
      (let-values ([(kind start end open-ended?) (scan s n i)])
        (case kind
          [(#f) (values n #t)]
          [(line-comment block-comment datum-comment)
           (if (or (fx= end n) (and open-ended? (not (eq? kind 'line-comment))))
               (values n #t)
               (datum-end end end))]
          [(prefix) (datum-end end end)]
          [(open) (list-end end)]
          [(close) (values last-end #f)]
          [else (values end open-ended?)])))

    (define (list-end i)
      (let loop ([i i] [depth 1])
        (let-values ([(kind start end open-ended?) (scan s n i)])
          (case kind
            [(#f) (values n #t)]
            [(open) (loop end (fx+ depth 1))]
            [(close) (if (fx= depth 1) (values end #f) (loop end (fx- depth 1)))]
            [else (if (and open-ended? (fx= end n)) (values n #t) (loop end depth))]))))

    (let blanks ([i i])
      (if (fx= i n)
          (values #f n n #f)
          (let ([c (at i)])
            (case c
              [(#\( #\[ #\{) (values 'open i (fx+ i 1) #f)]
              [(#\) #\] #\}) (values 'close i (fx+ i 1) #f)]
              [(#\' #\`) (values 'prefix i (fx+ i 1) #f)]
              [(#\,) (values 'prefix i (if (is? (fx+ i 1) #\@) (fx+ i 2) (fx+ i 1)) #f)]
              [(#\;) (values 'line-comment i (line-end i) #t)]
              [(#\") (string-lexeme i i)]
              [(#\#) (hash i)]
              [else
               (if (char-whitespace? c)
                   (blanks (fx+ i 1))
                   (atom i i))])))))

  (define (lex s emit)
    (unless (string? s)
      (assertion-violation 'lex "not a string" s))
    (let ([n (string-length s)])
      (let loop ([i 0] [closers '()] [depth 0])
        (let-values ([(kind start end open-ended?) (scan s n i)])
          (case kind
            [(#f) (values)]
            [(open)
             (let ([closer (case (string-ref s (fx- end 1)) [(#\() #\)] [(#\[) #\]] [else #\}])])
               (emit 'open start end (fx+ depth 1) #f #f)
               (loop end (cons closer closers) (fx+ depth 1)))]
            [(close)
             (cond
               [(null? closers)
                (emit 'close start end 0 #f #f)
                (loop end closers 0)]
               [else
                (emit 'close start end depth #f (not (char=? (string-ref s start) (car closers))))
                (loop end (cdr closers) (fx- depth 1))])]
            [else
             (emit (case kind [(line-comment block-comment datum-comment) 'comment] [else kind])
               start end depth open-ended? #f)
             (loop end closers depth)]))))))
