(library (sql scanner)
  (export dialect? identifier-char? next-token escape-state-after escape-continued? scan-tokens
          token-type token-start token-end token-closed? token-text token-word significant-token?)
  (import (chezscheme))

  (define (dialect? v) (and (memq v '(postgres sqlite)) #t))

  (define-record-type token
    (sealed #t)
    (fields type start end closed? escape?))

  (define (token-text text t)
    (substring text (token-start t) (token-end t)))

  (define (token-word text t)
    (and (eq? (token-type t) 'word) (string-downcase (token-text text t))))

  (define (significant-token? t)
    (not (memq (token-type t) '(space comment))))

  ;; PostgreSQL and SQLite count only ASCII blanks as space; every other
  ;; character above ASCII is part of an identifier.
  (define (space-char? c)
    (case c
      [(#\space #\tab #\newline #\return #\page #\vtab) #t]
      [else #f]))

  (define (digit? c) (char<=? #\0 c #\9))

  (define (identifier-start? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\_) (char>? c #\x7f)))

  (define (tag-char? c) (or (identifier-start? c) (digit? c)))

  (define (identifier-char? c) (or (tag-char? c) (char=? c #\$)))

  (define (number-char? c) (or (tag-char? c) (char=? c #\.)))

  ;; A backquote opens a name in SQLite, which the lexer reads for every
  ;; buffer, so it is never part of an operator.
  (define (operator-char? c)
    (case c
      [(#\~ #\! #\@ #\# #\^ #\& #\| #\? #\+ #\- #\* #\/ #\% #\< #\> #\=) #t]
      [else #f]))

  ;; A string of escape syntax, E'...', goes on in the next quoted part
  ;; after a line break, and that part keeps the backslash escapes.
  (define (escape-state-after state text t)
    (case (token-type t)
      [(string) (and (token-escape? t) 'string)]
      [(space)
       (and state
            (if (let loop ([i (token-start t)])
                  (and (fx< i (token-end t))
                       (or (char=? (string-ref text i) #\newline) (char=? (string-ref text i) #\return) (loop (fx+ i 1)))))
                'line
                state))]
      [(comment) (and state (char=? (string-ref text (token-start t)) #\-) state)]
      [else #f]))

  (define (escape-continued? state) (eq? state 'line))

  ;; The token of text at i. continued? says a quote there goes on with an
  ;; escape string; command? says no statement is being read, where the
  ;; sqlite3 shell reads a line starting with a dot as its command.
  (define (next-token text i dialect continued? command?)
    (let ([n (string-length text)]
          [postgres? (eq? dialect 'postgres)]
          [c (string-ref text i)])
      (define (at k) (if (fx< k n) (string-ref text k) #\nul))
      (define (token type end) (make-token type i end #t #f))
      (define (skip k pred)
        (if (and (fx< k n) (pred (string-ref text k))) (skip (fx+ k 1) pred) k))
      (define (line-end k)
        (skip k (lambda (c) (not (or (char=? c #\newline) (char=? c #\return))))))
      (define (quoted type k close backslash? doubled?)
        (let loop ([k k])
          (cond
            [(fx>= k n) (make-token type i n #f backslash?)]
            [(and backslash? (char=? (string-ref text k) #\\)) (loop (fx+ k 2))]
            [(char=? (string-ref text k) close)
             (if (and doubled? (char=? (at (fx+ k 1)) close))
                 (loop (fx+ k 2))
                 (make-token type i (fx+ k 1) #t backslash?))]
            [else (loop (fx+ k 1))])))
      (define (block-comment)
        (let loop ([k (fx+ i 2)] [depth 1])
          (cond
            [(fx>= k n) (make-token 'comment i n #f #f)]
            [(and (char=? (string-ref text k) #\*) (char=? (at (fx+ k 1)) #\/))
             (if (fx= depth 1) (token 'comment (fx+ k 2)) (loop (fx+ k 2) (fx- depth 1)))]
            [(and postgres? (char=? (string-ref text k) #\/) (char=? (at (fx+ k 1)) #\*))
             (loop (fx+ k 2) (fx+ depth 1))]
            [else (loop (fx+ k 1) depth)])))
      (define (dollar-delimiter-end)
        (let ([k (if (identifier-start? (at (fx+ i 1))) (skip (fx+ i 1) tag-char?) (fx+ i 1))])
          (and (char=? (at k) #\$) (fx+ k 1))))
      (define (dollar-string body)
        (let* ([delimiter (substring text i body)] [m (fx- body i)])
          (let search ([k body])
            (cond
              [(fx> (fx+ k m) n) (make-token 'string i n #f #f)]
              [(and (char=? (string-ref text k) #\$)
                    (let same ([j 1])
                      (or (fx= j m)
                          (and (char=? (string-ref text (fx+ k j)) (string-ref delimiter j)) (same (fx+ j 1))))))
               (token 'string (fx+ k m))]
              [else (search (fx+ k 1))]))))
      (define (number)
        (let loop ([k (skip i number-char?)])
          (if (and (memv (at k) '(#\+ #\-)) (memv (at (fx- k 1)) '(#\e #\E)) (digit? (at (fx+ k 1))))
              (loop (skip (fx+ k 1) number-char?))
              (token 'number k))))
      ;; A backslash command ends at its line's end, or at \\ after its
      ;; arguments, after which psql reads SQL again. A line's own \\ is a
      ;; command psql refuses, taking the rest of the line with it.
      (define (command)
        (if (char=? (at (fx+ i 1)) #\\)
            (token 'command (line-end i))
            (let loop ([k (fx+ i 1)])
              (cond
                [(or (fx>= k n) (memv (string-ref text k) '(#\newline #\return))) (token 'command k)]
                [(and (char=? (string-ref text k) #\\) (char=? (at (fx+ k 1)) #\\)) (token 'command (fx+ k 2))]
                [else (loop (fx+ k 1))]))))
      (define (colon)
        (let ([d (at (fx+ i 1))])
          (cond
            [(memv d '(#\: #\=)) (token 'operator (fx+ i 2))]
            [(identifier-start? d) (token 'variable (skip (fx+ i 1) tag-char?))]
            [(memv d '(#\' #\"))
             (let ([k (skip (fx+ i 2) tag-char?)])
               (if (and (fx> k (fx+ i 2)) (char=? (at k) d))
                   (token 'variable (fx+ k 1))
                   (token 'operator (fx+ i 1))))]
            [else (token 'operator (fx+ i 1))])))
      (define (sqlite-parameter)
        (let loop ([k (fx+ i 1)] [named? #f])
          (cond
            [(identifier-char? (at k)) (loop (fx+ k 1) #t)]
            [(and named? (char=? (at k) #\:) (char=? (at (fx+ k 1)) #\:)) (loop (fx+ k 2) named?)]
            [(and named? (char=? (at k) #\())
             (let ([close (skip (fx+ k 1) (lambda (c) (not (or (space-char? c) (char=? c #\))))))])
               (token 'parameter (if (char=? (at close) #\)) (fx+ close 1) close)))]
            [named? (token 'parameter k)]
            [else (token 'operator (fx+ i 1))])))
      ;; In SQLite ?, @ and # start a parameter even against an operator.
      (define (operator)
        (let loop ([k (fx+ i 1)])
          (if (and (operator-char? (at k))
                   (or postgres? (not (memv (at k) '(#\? #\@ #\#))))
                   (not (and (char=? (at k) #\-) (char=? (at (fx+ k 1)) #\-)))
                   (not (and (char=? (at k) #\/) (char=? (at (fx+ k 1)) #\*))))
              (loop (fx+ k 1))
              (token 'operator k))))
      (cond
        [(space-char? c) (token 'space (skip i space-char?))]
        [(and (char=? c #\-) (char=? (at (fx+ i 1)) #\-)) (token 'comment (line-end i))]
        [(and (char=? c #\/) (char=? (at (fx+ i 1)) #\*)) (block-comment)]
        [(char=? c #\') (quoted 'string (fx+ i 1) #\' continued? #t)]
        [(char=? c #\") (quoted 'quoted (fx+ i 1) #\" #f #t)]
        [(and (not postgres?) (char=? c #\`)) (quoted 'quoted (fx+ i 1) #\` #f #t)]
        [(and (not postgres?) (char=? c #\[)) (quoted 'quoted (fx+ i 1) #\] #f #f)]
        [(and postgres? (memv c '(#\e #\E)) (char=? (at (fx+ i 1)) #\'))
         (quoted 'string (fx+ i 2) #\' #t #t)]
        [(and (memv c '(#\x #\X #\b #\B #\n #\N)) (char=? (at (fx+ i 1)) #\'))
         (quoted 'string (fx+ i 2) #\' #f #t)]
        [(and postgres? (char=? c #\$) (digit? (at (fx+ i 1)))) (token 'parameter (skip (fx+ i 1) digit?))]
        [(and postgres? (char=? c #\$) (dollar-delimiter-end)) => dollar-string]
        [(identifier-start? c) (token 'word (skip i identifier-char?))]
        [(digit? c) (number)]
        [(and (char=? c #\.) (digit? (at (fx+ i 1)))) (number)]
        [(char=? c #\;) (token 'semi (fx+ i 1))]
        [(char=? c #\() (token 'open (fx+ i 1))]
        [(char=? c #\)) (token 'close (fx+ i 1))]
        [(char=? c #\,) (token 'comma (fx+ i 1))]
        [(char=? c #\.)
         (if (and command? (not postgres?) (char-alphabetic? (at (fx+ i 1)))
                  (or (fx= i 0) (char=? (string-ref text (fx- i 1)) #\newline)))
             (token 'command (line-end i))
             (token 'dot (fx+ i 1)))]
        [(and postgres? (char=? c #\[)) (token 'open-bracket (fx+ i 1))]
        [(and postgres? (char=? c #\])) (token 'close-bracket (fx+ i 1))]
        [(and postgres? (char=? c #\\))
         (if (memv (at (fx+ i 1)) '(#\; #\:)) (token 'operator (fx+ i 2)) (command))]
        [(and postgres? (char=? c #\:)) (colon)]
        [(and (not postgres?) (char=? c #\?)) (token 'parameter (skip (fx+ i 1) digit?))]
        [(and (not postgres?) (memv c '(#\: #\@ #\$ #\#))) (sqlite-parameter)]
        [(operator-char? c) (operator)]
        [else (token 'operator (fx+ i 1))])))

  (define (scan-tokens text dialect)
    (let ([n (string-length text)])
      (let loop ([i 0] [escape #f] [tokens '()])
        (if (fx>= i n)
            (reverse tokens)
            (let ([t (next-token text i dialect (escape-continued? escape) #f)])
              (loop (token-end t) (escape-state-after escape text t) (cons t tokens))))))))
