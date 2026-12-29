(library (sql statements)
  (export split-statements statement? statement-start statement-code-start statement-end statement-kind
          statement-terminated? statement-at unrunnable created-object
          statement-words statement-verb statement-summary
          make-reading reading-forget! reading-statement-at)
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

  ;; The one of two neighbours that a place between statements belongs to:
  ;; before, which ended last, or next, with no blank line between.
  ;; blank-line? takes where a stretch of the text starts and ends.
  (define (neighbour before next point blank-line?)
    (cond
      [(and before (not (blank-line? (statement-end before) point))) before]
      [(and next (not (blank-line? point (statement-start next)))) next]
      [else #f]))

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
          [else (neighbour before next point (lambda (from to) (blank-line-between? text from to)))]))))

  ;;; A long text that is edited

  ;; The statements read of a text from its start on, the last first. Each
  ;; is told by what stands before its end alone, so those that end before
  ;; an edit stay as they were.
  (define-record-type reading
    (sealed #t)
    (fields dialect (mutable statements))
    (protocol
      (lambda (new)
        (lambda (dialect)
          (unless (dialect? dialect) (assertion-violation 'make-reading "neither postgres nor sqlite" dialect))
          (new dialect '())))))

  ;; For a text that was changed from position on.
  (define (reading-forget! r position)
    (reading-statements-set! r
      (or (memp (lambda (s) (fx< (statement-end s) position)) (reading-statements r)) '())))

  (define (moved s by)
    (make-statement (fx+ by (statement-start s)) (fx+ by (statement-code-start s)) (fx+ by (statement-end s)) (statement-kind s)
      (statement-terminated? s) (and (statement-command s) (fx+ by (statement-command s)))))

  (define first-chunk 4000)

  ;; Reads the statements that end after the last one read: two for a COPY
  ;; and its data, else one, or none at the text's end. What a chunk of the
  ;; text ends within is read again with more of it.
  (define (read-on dialect text-of size from)
    ;; Whether a comment follows on the line of a statement is told by there
    ;; being text before it.
    (let* ([back (if (fx> from 0) 1 0)] [start (fx- from back)])
      (let loop ([length first-chunk])
        (let* ([to (fxmin size (fx+ start length))] [whole? (fx= to size)] [text (text-of start to)])
          (let-values ([(s next) (read-statement text dialect back)])
            (define (complete? s) (and (statement-terminated? s) (fx< (statement-end s) (string-length text))))
            (cond
              [(not s) (if whole? '() (loop (fx* 2 length)))]
              [(not (or whole? (complete? s))) (loop (fx* 2 length))]
              [(not (eq? 'copy (statement-kind s))) (list (moved s start))]
              [else
               (let-values ([(data after) (copy-data text (statement-end s))])
                 (cond
                   [(and data (or whole? (complete? data))) (list (moved s start) (moved data start))]
                   [whole? (list (moved s start))]
                   [else (loop (fx* 2 length))]))]))))))

  ;; As statement-at, of a text of size characters that text-of gives the
  ;; part of between two positions.
  (define (reading-statement-at r text-of size point)
    (define (blank-line? from to) (let ([text (text-of from to)]) (blank-line-between? text 0 (string-length text))))
    (define (choose before next)
      (if (and next (fx<= (statement-start next) point)) next (neighbour before next point blank-line?)))
    (define (remember! s) (when (statement-terminated? s) (reading-statements-set! r (cons s (reading-statements r)))))
    ;; What is not ended is read anew each time.
    (define (read-from last)
      (let ([more (read-on (reading-dialect r) text-of size (if last (statement-end last) 0))])
        (for-each remember! more)
        (cond
          [(null? more) (choose last #f)]
          [(fx> (statement-end (car more)) point) (choose last (car more))]
          [(null? (cdr more)) (if (statement-terminated? (car more)) (read-from (car more)) (choose (car more) #f))]
          [(fx> (statement-end (cadr more)) point) (choose (car more) (cadr more))]
          [(statement-terminated? (cadr more)) (read-from (cadr more))]
          [else (choose (cadr more) #f)])))
    (let find-read ([read (reading-statements r)] [next #f])
      (cond
        [(null? read) (if next (choose #f next) (read-from #f))]
        [(fx> (statement-end (car read)) point) (find-read (cdr read) (car read))]
        [next (choose (car read) next)]
        [else (read-from (car read))])))

  ;;; What a statement is called

  (define (significant-tokens text statement dialect)
    (let ([sql (substring text (statement-code-start statement) (statement-end statement))])
      (values sql (filter (lambda (t) (and (significant-token? t) (not (eq? 'semi (token-type t))))) (scan-tokens sql dialect)))))

  ;; The words of the statement outside brackets, strings and quotes, in
  ;; small letters.
  (define (statement-words text statement dialect)
    (let-values ([(sql tokens) (significant-tokens text statement dialect)])
      (map (lambda (t) (token-word sql t)) (filter (lambda (t) (eq? 'word (token-type t))) (outside-brackets tokens)))))

  (define (outside-brackets tokens)
    (let loop ([tokens tokens] [depth 0] [kept '()])
      (cond
        [(null? tokens) (reverse kept)]
        [(eq? 'open (token-type (car tokens))) (loop (cdr tokens) (fx+ depth 1) (if (fx= depth 0) (cons (car tokens) kept) kept))]
        [(and (eq? 'close (token-type (car tokens))) (fx> depth 0)) (loop (cdr tokens) (fx- depth 1) (if (fx= depth 1) (cons (car tokens) kept) kept))]
        [(fx> depth 0) (loop (cdr tokens) depth kept)]
        [else (loop (cdr tokens) depth (cons (car tokens) kept))])))

  (define (main-verb words)
    (cond
      [(null? words) #f]
      [(string=? "with" (car words)) (or (find (lambda (w) (member w '("select" "insert" "update" "delete" "merge" "values"))) (cdr words)) "with")]
      [(member (car words) '("values" "table")) "select"]
      [else (car words)]))

  ;; What it does, in one word: for WITH the word of the query after it.
  (define (statement-verb text statement dialect) (main-verb (statement-words text statement dialect)))

  (define kinds-of-object
    '("table" "view" "index" "trigger" "function" "procedure" "aggregate" "type" "domain" "sequence" "schema" "extension" "rule" "policy" "database" "role" "user"
      "server" "publication" "subscription" "owned" "event" "materialized" "column" "constraint" "operator" "cast" "collation" "language" "tablespace"))

  (define (statement-summary text statement dialect)
    (let*-values ([(sql all) (significant-tokens text statement dialect)] [(tokens) (values (outside-brackets all))])
      (define (word tokens) (and (pair? tokens) (token-word sql (car tokens))))
      (define (name tokens)
        (if (and (pair? tokens) (memq (token-type (car tokens)) '(word quoted)))
            (let loop ([last (car tokens)] [rest (cdr tokens)])
              (if (and (pair? rest) (eq? 'dot (token-type (car rest))) (pair? (cdr rest)))
                  (loop (cadr rest) (cddr rest))
                  (substring sql (token-start (car tokens)) (token-end last))))
            #f))
      (define (skip tokens . words) (if (member (word tokens) words) (apply skip (cdr tokens) words) tokens))
      (define (after tokens . words) (cond [(null? tokens) '()] [(member (word tokens) words) (cdr tokens)] [else (apply after (cdr tokens) words)]))
      (define (with verb object) (if object (string-append verb " " object) verb))
      (define (from-verb verb)
        (let loop ([tokens tokens]) (cond [(null? tokens) '()] [(equal? verb (word tokens)) tokens] [else (loop (cdr tokens))])))
      (let* ([verb (or (main-verb (filter values (map (lambda (t) (token-word sql t)) tokens))) "")] [rest (let ([at (from-verb verb)]) (if (pair? at) (cdr at) (if (pair? tokens) (cdr tokens) '())))])
        (cond
          [(string=? verb "") (if (null? all) "" (substring sql (token-start (car all)) (fxmin (string-length sql) (fx+ 20 (token-start (car all))))))]
          [(string=? verb "select") (with verb (name (skip (if (equal? "table" (word tokens)) rest (after rest "from")) "only" "lateral")))]
          [(string=? verb "delete") (with verb (name (skip (after rest "from") "only")))]
          [(member verb '("insert" "replace" "merge")) (with verb (name (skip (after rest "into") "only")))]
          [(string=? verb "update") (with verb (name (skip rest "or" "rollback" "abort" "replace" "fail" "ignore" "only")))]
          [(member verb '("truncate" "vacuum" "analyze" "analyse" "cluster" "copy" "lock" "reindex" "call" "refresh" "set" "show" "reset" "pragma" "savepoint" "listen" "notify" "attach" "detach" "execute" "prepare" "deallocate" "fetch" "declare" "discard" "do"))
           (with verb (name (skip (if (and (pair? rest) (eq? 'open (token-type (car rest))) (pair? (cdr rest))) (cddr rest) rest) "table" "full" "freeze" "verbose" "analyze" "only" "materialized" "view" "concurrently" "index" "local" "session" "database")))]
          [(member verb '("create" "alter" "drop" "comment"))
           (let* ([rest (skip rest "or" "replace" "temp" "temporary" "unlogged" "global" "recursive" "unique" "virtual" "trusted" "foreign" "on")]
                  [kind (and (member (word rest) kinds-of-object) (word rest))] [kind-end (if (member kind '("materialized" "owned" "event")) (cdr rest) rest)])
             (if kind (with (string-append verb " " (or (word kind-end) kind)) (name (skip (if (pair? kind-end) (cdr kind-end) '()) "if" "not" "exists" "concurrently" "only"))) verb))]
          [(string=? verb "explain") (with verb (and (pair? rest) (main-verb (filter values (map (lambda (t) (token-word sql t)) (skip rest "analyze" "verbose" "query" "plan"))))))]
          [(and (string=? verb "rollback") (equal? "to" (word (skip rest "transaction" "work")))) (with "rollback to" (name (skip rest "transaction" "work" "to" "savepoint")))]
          [else verb]))))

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
