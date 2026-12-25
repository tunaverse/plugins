(library (sql statements)
  (export split-statements statement? statement-start statement-code-start statement-end statement-kind
          statement-terminated? statement-at unrunnable created-object)
  (import (chezscheme) (sql scanner))

  (define-record-type statement
    (sealed #t)
    (fields start code-start end kind terminated? command))

  (define (check-text who text)
    (unless (string? text) (assertion-violation who "not a string" text)))

  (define (check-position who text position)
    (unless (and (fixnum? position) (fx<= 0 position (string-length text)))
      (assertion-violation who "not a position in the text" position)))

  (define (newlines text from to)
    (let loop ([i from] [count 0])
      (if (fx>= i to)
          count
          (loop (fx+ i 1) (if (char=? (string-ref text i) #\newline) (fx+ count 1) count)))))

  (define (line-number text position)
    (fx+ 1 (newlines text 0 position)))

  ;; These psql commands send the query buffer, so they end a statement.
  (define send-commands '("g" "gx" "gset" "gexec" "gdesc" "crosstabview" "watch"))

  (define (sends-buffer? text t)
    (let ([name-end (let loop ([i (fx+ (token-start t) 1)])
                      (if (and (fx< i (token-end t)) (char-alphabetic? (string-ref text i))) (loop (fx+ i 1)) i))])
      (and (member (substring text (fx+ (token-start t) 1) name-end) send-commands) #t)))

  ;; psql keeps a BEGIN ATOMIC body whole only in these statements.
  (define (routine? words)
    (and (pair? words) (string=? (car words) "create")
         (let* ([rest (cdr words)]
                [rest (if (and (pair? rest) (pair? (cdr rest)) (string=? (car rest) "or") (string=? (cadr rest) "replace"))
                          (cddr rest)
                          rest)])
           (and (pair? rest) (member (car rest) '("function" "procedure")) #t))))

  ;; As sqlite3_complete: a trigger ends only at a ; after END after ;.
  (define (trigger? words)
    (let* ([words (if (and (pair? words) (string=? (car words) "explain")) (cdr words) words)]
           [words (if (and (pair? words) (pair? (cdr words)) (string=? (car words) "query") (string=? (cadr words) "plan"))
                      (cddr words)
                      words)])
      (and (pair? words) (string=? (car words) "create")
           (let* ([rest (cdr words)]
                  [rest (if (and (pair? rest) (member (car rest) '("temp" "temporary"))) (cdr rest) rest)])
             (and (pair? rest) (string=? (car rest) "trigger"))))))

  (define (read-statement text dialect pos)
    (let ([n (string-length text)]
          [postgres? (eq? dialect 'postgres)]
          [start #f]
          [code-start #f]
          [last-end pos]
          [same-line? (fx> pos 0)]
          [escape #f]
          [parens 0]
          [blocks 0]
          [words '()]
          [word-count 0]
          [previous-word #f]
          [from-stdin? #f]
          [semi-before? #f]
          [end-after-semi? #f]
          [command #f])
      ;; words holds the statement's first words, oldest first, which is
      ;; all that says what kind of statement it is.
      (define (note-word! word)
        (when (fx< word-count 6)
          (set! words (append words (list word)))
          (set! word-count (fx+ word-count 1))))
      (define (copy?)
        (and from-stdin? (pair? words) (string=? (car words) "copy")))
      (define (end-statement end)
        (values (make-statement (or start code-start) code-start end (if (copy?) 'copy 'sql) #t command) end))
      (let loop ([i pos])
        (if (fx>= i n)
            (if code-start
                (values (make-statement (or start code-start) code-start last-end (if (copy?) 'copy 'sql) #f command) n)
                (values #f n))
            (let* ([t (next-token text i dialect (escape-continued? escape) (not code-start))]
                   [type (token-type t)]
                   [end (token-end t)])
              (set! escape (escape-state-after escape text t))
              (case type
                [(space)
                 (let ([breaks (newlines text i end)])
                   (when (fx> breaks 0) (set! same-line? #f))
                   (when (and (not code-start) (fx> breaks 1)) (set! start #f)))
                 (loop end)]
                [(comment)
                 (cond
                   [code-start (set! last-end end)]
                   [(not (or start same-line?)) (set! start i)])
                 (loop end)]
                [(command)
                 (cond
                   [(not code-start)
                    (values (make-statement (or start i) i end (if postgres? 'psql-command 'shell-command) #t i) end)]
                   [else
                    (unless command (set! command i))
                    (set! last-end end)
                    (if (sends-buffer? text t) (end-statement end) (loop end))])]
                [(semi)
                 (cond
                   [(not code-start) (set! start #f) (loop end)]
                   [(and postgres? (or (fx> parens 0) (fx> blocks 0))) (set! last-end end) (loop end)]
                   [(and (not postgres?) (trigger? words) (not end-after-semi?))
                    (set! semi-before? #t)
                    (set! end-after-semi? #f)
                    (set! last-end end)
                    (loop end)]
                   [else (end-statement end)])]
                [else
                 (unless code-start (set! code-start i))
                 (set! last-end end)
                 ;; psql takes the backslash of \; and \: off before sending,
                 ;; which a run does not.
                 (when (and postgres? (eq? type 'operator) (char=? (string-ref text i) #\\) (not command))
                   (set! command i))
                 (let ([word (token-word text t)])
                   (set! end-after-semi? (and semi-before? word (string=? word "end")))
                   (set! semi-before? #f)
                   (case type
                     [(open) (set! parens (fx+ parens 1))]
                     [(close) (set! parens (fxmax 0 (fx- parens 1)))]
                     [else (void)])
                   (when (and word (fx= parens 0))
                     (note-word! word)
                     (when (and previous-word (string=? previous-word "from") (string=? word "stdin"))
                       (set! from-stdin? #t))
                     (set! previous-word word)
                     (when (and postgres? (routine? words))
                       (cond
                         [(string=? word "begin") (set! blocks (fx+ blocks 1))]
                         [(and (string=? word "case") (fx> blocks 0)) (set! blocks (fx+ blocks 1))]
                         [(and (string=? word "end") (fx> blocks 0)) (set! blocks (fx- blocks 1))]))))
                 (loop end)]))))))

  (define (copy-data text end)
    (let ([n (string-length text)])
      (define (line-end i)
        (if (and (fx< i n) (not (char=? (string-ref text i) #\newline))) (line-end (fx+ i 1)) i))
      (let ([data (fx+ (line-end end) 1)])
        (if (fx>= data n)
            (values #f n)
            (let next ([line data])
              (let* ([stop (line-end line)]
                     [done? (member (substring text line stop) '("\\." "\\.\r"))])
                (if (or done? (fx>= (fx+ stop 1) n))
                    (values (make-statement data data stop 'copy-data (and done? #t) #f) stop)
                    (next (fx+ stop 1)))))))))

  (define (split-statements text dialect)
    (check-text 'split-statements text)
    (unless (dialect? dialect) (assertion-violation 'split-statements "neither postgres nor sqlite" dialect))
    (let loop ([pos 0] [statements '()])
      (let-values ([(s next) (read-statement text dialect pos)])
        (cond
          [(not s) (reverse statements)]
          [(eq? (statement-kind s) 'copy)
           (let-values ([(data after) (copy-data text (statement-end s))])
             (if data
                 (loop after (cons* data s statements))
                 (loop after (cons s statements))))]
          [else (loop next (cons s statements))]))))

  (define (blank-line-between? text from to)
    (let loop ([i from] [newline? #f])
      (and (fx< i to)
           (let ([c (string-ref text i)])
             (cond
               [(char=? c #\newline) (or newline? (loop (fx+ i 1) #t))]
               [(char-whitespace? c) (loop (fx+ i 1) newline?)]
               [else (loop (fx+ i 1) #f)])))))

  (define (statement-at text statements point)
    (check-text 'statement-at text)
    (unless (and (list? statements) (for-all statement? statements))
      (assertion-violation 'statement-at "not a list of statements" statements))
    (check-position 'statement-at text point)
    (let loop ([rest statements] [before #f])
      (let ([next (and (pair? rest) (car rest))])
        (cond
          [(and next (fx<= (statement-end next) point)) (loop (cdr rest) next)]
          [(and next (fx<= (statement-start next) point)) next]
          [(and before (not (blank-line-between? text (statement-end before) point))) before]
          [(and next (not (blank-line-between? text point (statement-start next)))) next]
          [else #f]))))

  (define (unrunnable text statements)
    (check-text 'unrunnable text)
    (unless (and (list? statements) (for-all statement? statements))
      (assertion-violation 'unrunnable "not a list of statements" statements))
    (exists
      (lambda (s)
        (define (refusal why position) (cons why (line-number text position)))
        (cond
          [(statement-command s)
           => (lambda (i) (refusal (if (char=? (string-ref text i) #\\) 'psql-command 'shell-command) i))]
          [(memq (statement-kind s) '(copy copy-data)) (refusal 'copy-from-stdin (statement-code-start s))]
          [else #f]))
      statements))

  (define object-kinds
    '("table" "view" "index" "trigger" "function" "procedure" "aggregate" "type" "domain" "sequence" "schema"
      "extension" "rule" "policy" "database" "role" "user" "server" "publication" "subscription"))

  (define object-modifiers
    '("or" "replace" "temp" "temporary" "unlogged" "global" "local" "recursive" "unique" "materialized"
      "virtual" "constraint" "trusted" "foreign" "event"))

  (define (created-object text statement dialect)
    (check-text 'created-object text)
    (unless (statement? statement) (assertion-violation 'created-object "not a statement" statement))
    (unless (dialect? dialect) (assertion-violation 'created-object "neither postgres nor sqlite" dialect))
    (let* ([from (statement-code-start statement)]
           [sql (substring text from (statement-end statement))]
           [tokens (filter significant-token? (scan-tokens sql dialect))])
      (define (word tokens) (and (pair? tokens) (token-word sql (car tokens))))
      (define (skip-words tokens words)
        (if (member (word tokens) words) (skip-words (cdr tokens) words) tokens))
      (define (name? tokens)
        (and (pair? tokens) (memq (token-type (car tokens)) '(word quoted))))
      (define (found kind first last prefix)
        (values kind
                (string-append prefix (substring sql (token-start first) (token-end last)))
                (fx+ from (token-start first))))
      (define (qualified kind tokens prefix)
        (if (name? tokens)
            (let loop ([rest tokens])
              (if (and (pair? (cdr rest)) (eq? (token-type (cadr rest)) 'dot) (name? (cddr rest)))
                  (loop (cddr rest))
                  (found kind (car tokens) (car rest) prefix)))
            (values #f #f #f)))
      (if (and (eq? (statement-kind statement) 'sql) (equal? (word tokens) "create"))
          (let* ([tokens (skip-words (cdr tokens) object-modifiers)]
                 [kind (word tokens)])
            (if (and (member kind object-kinds) (not (equal? (word (cdr tokens)) "mapping")))
                (let* ([rest (skip-words (cdr tokens) '("concurrently"))]
                       [rest (if (equal? (word rest) "if") (skip-words rest '("if" "not" "exists")) rest)])
                  (if (and (string=? kind "index") (equal? (word rest) "on"))
                      (qualified 'index (skip-words (cdr rest) '("only")) "on ")
                      (qualified (string->symbol kind) rest "")))
                (values #f #f #f)))
          (values #f #f #f)))))
