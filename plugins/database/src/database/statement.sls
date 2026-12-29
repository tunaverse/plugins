(library (database statement)
  (export make-dialect dialect? dialect-name quote-name written-name
          bound bound? bound-value bound-type numbered-text
          statement-sql statement-text join
          postgres-dialect sqlite-dialect
          hexadecimal first-word)
  (import (chezscheme) (only (sql scanner) next-token significant-token? token-word token-end) (database rows))

  ;; bind takes a value, its type and the parameter's number, and returns
  ;; the SQL that names the parameter and the value to send for it. literal
  ;; takes a value and its type.
  (define-record-type dialect
    (nongenerative)
    (sealed #t)
    (fields name bind literal))

  (define-record-type (parameter bound bound?)
    (nongenerative)
    (sealed #t)
    (fields (immutable value bound-value) (immutable type bound-type)))

  ;; SQL that names its own parameters, with their values in the order of
  ;; their numbers. A statement holds it with no other parameters.
  (define-record-type (numbered-sql numbered-text numbered-sql?)
    (nongenerative)
    (sealed #t)
    (fields sql values))

  (define (join separator parts)
    (if (null? parts)
        '()
        (cons (car parts) (fold-right (lambda (part rest) (cons* separator part rest)) '() (cdr parts)))))

  (define (doubled s quotation)
    (let-values ([(port text) (open-string-output-port)])
      (put-char port quotation)
      (string-for-each
        (lambda (c)
          (when (char=? c quotation) (put-char port c))
          (put-char port c))
        s)
      (put-char port quotation)
      (text)))

  (define (quote-name name) (doubled name #\"))

  (define reserved
    (let ([words (make-hashtable string-hash string=?)])
      (for-each
        (lambda (word) (hashtable-set! words (symbol->string word) #t))
        '(;; PostgreSQL's keywords that some place refuses as a name
          all analyse analyze and any array as asc asymmetric authorization between bigint binary bit boolean both case
          cast char character check coalesce collate collation column concurrently constraint create cross
          current_catalog current_date current_role current_schema current_time current_timestamp current_user dec
          decimal default deferrable desc distinct do else end except exists extract false fetch float for foreign
          freeze from full grant greatest group grouping having ilike in initially inner inout int integer intersect
          interval into is isnull join json json_array json_arrayagg json_exists json_object json_objectagg json_query
          json_scalar json_serialize json_table json_value lateral leading least left like limit localtime
          localtimestamp merge_action national natural nchar none normalize not notnull null nullif numeric offset on
          only or order out outer overlaps overlay placing position precision primary real references returning right
          row select session_user setof similar smallint some substring symmetric system_user table tablesample then
          time timestamp to trailing treat trim true union unique user using values varchar variadic verbose when where
          window with xmlattributes xmlconcat xmlelement xmlexists xmlforest xmlnamespaces xmlparse xmlpi xmlroot
          xmlserialize xmltable
          ;; SQLite's others
          abort action add after alter always attach autoincrement before begin by cascade commit conflict current
          database deferred delete detach drop each escape exclude exclusive explain fail filter first following
          generated glob groups if ignore immediate index indexed insert instead key last match materialized no nothing
          nulls others over partition plan pragma preceding query raise range recursive regexp reindex release rename
          replace restrict rollback rows savepoint set temp temporary ties transaction trigger unbounded update vacuum
          view virtual without))
      words))

  ;; PostgreSQL folds an unquoted name to lower case.
  (define (written-name dialect name)
    (define (first? c)
      (or (char<=? #\a c #\z) (char=? c #\_) (and (eq? (dialect-name dialect) 'sqlite) (char<=? #\A c #\Z))))
    (if (and (fx> (string-length name) 0)
             (first? (string-ref name 0))
             (for-all (lambda (c) (or (first? c) (char<=? #\0 c #\9))) (string->list name))
             (not (hashtable-contains? reserved (string-downcase name))))
        name
        (quote-name name)))

  (define (statement-sql dialect parts)
    (let-values ([(port text) (open-string-output-port)])
      (let ([values-sent '()] [n 0])
        (let walk ([part parts])
          (cond
            [(string? part) (put-string port part)]
            [(bound? part)
             (set! n (fx+ n 1))
             (let-values ([(sql value) ((dialect-bind dialect) (bound-value part) (bound-type part) n)])
               (put-string port sql)
               (set! values-sent (cons value values-sent)))]
            [(numbered-sql? part)
             (put-string port (numbered-sql-sql part))
             (set! values-sent (append (reverse (numbered-sql-values part)) values-sent))]
            [(list? part) (for-each walk part)]
            [else (assertion-violation 'statement-sql "not a part of a statement" part)]))
        (values (text) (reverse values-sent)))))

  (define (statement-text dialect parts)
    (let-values ([(port text) (open-string-output-port)])
      (let walk ([part parts])
        (cond
          [(string? part) (put-string port part)]
          [(bound? part) (put-string port ((dialect-literal dialect) (bound-value part) (bound-type part)))]
          [(list? part) (for-each walk part)]
          [else (assertion-violation 'statement-text "not a part of a statement" part)]))
      (text)))

  (define (first-word dialect sql)
    (let loop ([i 0])
      (and (fx< i (string-length sql))
           (let ([t (next-token sql i (dialect-name dialect) #f #f)])
             (if (significant-token? t) (token-word sql t) (loop (token-end t)))))))

  (define (hexadecimal bytes)
    (let ([digits "0123456789abcdef"] [s (make-string (fx* 2 (bytevector-length bytes)))])
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)) s)
        (let ([b (bytevector-u8-ref bytes i)])
          (string-set! s (fx* 2 i) (string-ref digits (fxsrl b 4)))
          (string-set! s (fx+ (fx* 2 i) 1) (string-ref digits (fxand b 15)))))))

  (define (contains-char? s c) (exists (lambda (x) (char=? x c)) (string->list s)))

  (define number-types '("smallint" "integer" "bigint" "numeric" "double precision" "oid"))

  ;; NaN and Infinity are numbers PostgreSQL shows and reads only as text.
  (define (plain-number? s)
    (define n (string-length s))
    (define (digits i) (if (and (fx< i n) (char<=? #\0 (string-ref s i) #\9)) (digits (fx+ i 1)) i))
    (define (one-of? i . cs) (and (fx< i n) (memv (string-ref s i) cs)))
    (let* ([start (if (one-of? 0 #\-) 1 0)] [whole (digits start)]
           [fraction (if (one-of? whole #\.) (digits (fx+ whole 1)) whole)])
      (and (fx> whole start)
           (not (one-of? (fx- fraction 1) #\.))
           (or (fx= fraction n)
               (and (one-of? fraction #\e #\E)
                    (let* ([sign (fx+ fraction 1)] [power (if (one-of? sign #\- #\+) (fx+ sign 1) sign)] [end (digits power)])
                      (and (fx> end power) (fx= end n))))))))

  (define (negative-zero? s) (and (char=? #\- (string-ref s 0)) (zero? (string->number s))))

  ;; A backslash is ordinary in '…' only while standard_conforming_strings
  ;; is on, and means itself doubled in E'…' whatever is set.
  (define (postgres-string s)
    (if (contains-char? s #\\)
        (string-append " E"
          (doubled (apply string-append (map (lambda (c) (if (char=? c #\\) "\\\\" (string c))) (string->list s))) #\'))
        (doubled s #\')))

  (define (postgres-literal v type)
    (cond
      [(not v) "NULL"]
      [(damaged? v) (string-append "convert_from('\\x" (hexadecimal (damaged-bytes v)) "', 'SQL_ASCII')")]
      [(bytevector? v) (string-append "'\\x" (hexadecimal v) "'::bytea")]
      [(number? v) (number->string v)]
      [(and (equal? type "boolean") (assoc v '(("t" . "true") ("f" . "false")))) => cdr]
      ;; -0 unquoted is the integer 0 negated, which loses a float's sign.
      [(and (member type number-types) (plain-number? v) (not (negative-zero? v))) v]
      ;; Beside a real, 1.1 is of double precision and equals none.
      [(equal? type "real") (string-append (postgres-string v) "::real")]
      [else (postgres-string v)]))

  (define postgres-dialect
    (make-dialect 'postgres
      (lambda (v type n)
        (cond
          [(damaged? v) (values (format "convert_from($~a, 'SQL_ASCII')" n) (damaged-bytes v))]
          [type (values (format "$~a::~a" n type) v)]
          [else (values (format "$~a" n) v)]))
      postgres-literal))

  (define (sqlite-real x)
    (cond
      [(fl= x +inf.0) "9e999"]
      [(fl= x -inf.0) "-9e999"]
      [else (parameterize ([print-radix 10] [print-precision #f] [print-subnormal-precision #f]) (number->string x))]))

  ;; A string cannot hold NUL, and SQLite ends SQL text at one. The bytes of
  ;; the whole would have to be in the file's own encoding.
  (define (with-nul s)
    (let loop ([i 0] [start 0] [parts '()])
      (cond
        [(fx= i (string-length s))
         (string-append "(" (apply string-append (reverse (cons (doubled (substring s start i) #\') parts))) ")")]
        [(char=? #\nul (string-ref s i)) (loop (fx+ i 1) (fx+ i 1) (cons* " || char(0) || " (doubled (substring s start i) #\') parts))]
        [else (loop (fx+ i 1) start parts)])))

  (define (sqlite-literal v type)
    (cond
      [(not v) "NULL"]
      [(damaged? v) (string-append "+cast(X'" (hexadecimal (damaged-bytes v)) "' as text)")]
      [(bytevector? v) (string-append "X'" (hexadecimal v) "'")]
      [(flonum? v) (sqlite-real v)]
      [(number? v) (number->string v)]
      [(contains-char? v #\nul) (with-nul v)]
      [else (doubled v #\')]))

  ;; A cast has an affinity, by which SQLite would convert the column it is
  ;; compared with; the plus sign takes it away.
  (define sqlite-dialect
    (make-dialect 'sqlite
      (lambda (v type n)
        (if (damaged? v)
            (values (format "+cast(?~a as text)" n) (damaged-bytes v))
            (values (format "?~a" n) v)))
      sqlite-literal)))
