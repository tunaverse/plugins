(library (emacs-lisp lexer)
  (export lex)
  (import (chezscheme))

  ;; The reader takes every character up to space, and the no-break space,
  ;; as whitespace.
  (define (blank? c) (or (char<=? c #\space) (char=? c #\xA0)))

  (define (delimiter? c)
    (case c
      [(#\( #\) #\[ #\] #\" #\' #\` #\, #\;) #t]
      [else (blank? c)]))

  (define (decimal-digit? c) (char<=? #\0 c #\9))

  (define (octal-digit? c) (char<=? #\0 c #\7))

  (define (hex-digit? c)
    (or (decimal-digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F)))

  ;; Text being edited is often broken, so text the reader refuses still
  ;; becomes lexemes and nothing raises.
  (define (scan s n i)

    (define (at i) (string-ref s i))

    (define (is? i c) (and (fx< i n) (char=? (at i) c)))

    (define (digits-end i count digit?)
      (if (and (fx< i n) (fx> count 0) (digit? (at i))) (digits-end (fx+ i 1) (fx- count 1) digit?) i))

    (define (symbol-end i)
      (cond
        [(fx= i n) (values n #f)]
        [(char=? (at i) #\\)
         (if (fx= (fx+ i 1) n) (values n #t) (symbol-end (fx+ i 2)))]
        [(delimiter? (at i)) (values i #f)]
        [else (symbol-end (fx+ i 1))]))

    (define (atom start from)
      (let-values ([(end open-ended?) (symbol-end from)])
        (values 'atom start end open-ended?)))

    (define (string-lexeme start)
      (let loop ([j (fx+ start 1)])
        (cond
          [(fx>= j n) (values 'string start n #t)]
          [(char=? (at j) #\") (values 'string start (fx+ j 1) #f)]
          [(char=? (at j) #\\) (loop (fx+ j 2))]
          [else (loop (fx+ j 1))])))

    (define (line-comment start)
      (let loop ([j start])
        (if (or (fx= j n) (char=? (at j) #\newline))
            (values 'comment start j #t)
            (loop (fx+ j 1)))))

    (define (character start k)
      (cond
        [(fx= k n) (values 'atom start n #t)]
        [(not (char=? (at k) #\\)) (values 'atom start (fx+ k 1) #f)]
        [(fx= (fx+ k 1) n) (values 'atom start n #t)]
        [else
         (let* ([j (fx+ k 1)] [c (at j)])
           (cond
             [(and (memv c '(#\C #\M #\S #\H #\A #\s)) (is? (fx+ j 1) #\-)) (character start (fx+ j 2))]
             [(char=? c #\^) (character start (fx+ j 1))]
             [(char=? c #\x) (values 'atom start (digits-end (fx+ j 1) n hex-digit?) #f)]
             [(char=? c #\u) (values 'atom start (digits-end (fx+ j 1) 4 hex-digit?) #f)]
             [(char=? c #\U) (values 'atom start (digits-end (fx+ j 1) 8 hex-digit?) #f)]
             [(and (char=? c #\N) (is? (fx+ j 1) #\{))
              (let loop ([e (fx+ j 2)])
                (cond
                  [(fx= e n) (values 'atom start n #t)]
                  [(char=? (at e) #\}) (values 'atom start (fx+ e 1) #f)]
                  [else (loop (fx+ e 1))]))]
             [(octal-digit? c) (values 'atom start (digits-end j 3 octal-digit?) #f)]
             [else (values 'atom start (fx+ j 1) #f)]))]))

    (define (hash start)
      (let ([j (fx+ start 1)])
        (if (fx= j n)
            (values 'atom start n #f)
            (case (at j)
              [(#\' ) (values 'prefix start (fx+ j 1) #f)]
              [(#\( #\[) (values 'open start (fx+ j 1) #f)]
              [(#\!) (line-comment start)]
              [(#\s) (if (is? (fx+ j 1) #\() (values 'open start (fx+ j 2) #f) (atom start j))]
              ;; #^[ and #^^[ write char tables.
              [(#\^)
               (let ([k (if (is? (fx+ j 1) #\^) (fx+ j 2) (fx+ j 1))])
                 (if (is? k #\[) (values 'open start (fx+ k 1) #f) (atom start j)))]
              ;; #&8"..." writes a bool vector.
              [(#\&) (values 'prefix start (digits-end (fx+ j 1) n decimal-digit?) #f)]
              [else
               (if (decimal-digit? (at j))
                   (let ([k (digits-end j n decimal-digit?)])
                     (cond
                       [(is? k #\=) (values 'prefix start (fx+ k 1) #f)]
                       [(is? k #\#) (values 'atom start (fx+ k 1) #f)]
                       [else (atom start k)]))
                   (atom start j))]))))

    (let blanks ([i i])
      (if (fx= i n)
          (values #f n n #f)
          (let ([c (at i)])
            (case c
              [(#\( #\[) (values 'open i (fx+ i 1) #f)]
              [(#\) #\]) (values 'close i (fx+ i 1) #f)]
              [(#\' #\`) (values 'prefix i (fx+ i 1) #f)]
              [(#\,) (values 'prefix i (if (is? (fx+ i 1) #\@) (fx+ i 2) (fx+ i 1)) #f)]
              [(#\;) (line-comment i)]
              [(#\") (string-lexeme i)]
              [(#\#) (hash i)]
              [(#\?) (character i (fx+ i 1))]
              [else
               (if (blank? c)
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
             (emit 'open start end (fx+ depth 1) #f #f)
             (loop end (cons (if (char=? (string-ref s (fx- end 1)) #\[) #\] #\)) closers) (fx+ depth 1))]
            [(close)
             (cond
               [(null? closers)
                (emit 'close start end 0 #f #f)
                (loop end closers 0)]
               [else
                (emit 'close start end depth #f (not (char=? (string-ref s start) (car closers))))
                (loop end (cdr closers) (fx- depth 1))])]
            [else
             (emit kind start end depth open-ended? #f)
             (loop end closers depth)]))))))
