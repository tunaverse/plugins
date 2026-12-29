(library (database shown)
  (export field-kind field-short-type short-type field-choices
          cell-text cell-word cell-breaks whole-text copied-text one-line squeezed
          size-text grouped rounded-text about-rows plural text-columns fitted-width default-width widest narrowest
          json-layout json-colours
          make-new-reference new-reference? new-reference-name real-value? json-compact)
  (import (chezscheme) (database rows) (database catalogue))

  (define-record-type new-reference (sealed #t) (fields name))

  (define (real-value? v) (not (or (symbol? v) (new-reference? v))))

  (define most-shown 160)

  ;; A text of more letters has its size said, as one that the rows of a
  ;; table are read without the rest of has.
  (define long 1000)

  (define (starts-with? s start)
    (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

  (define (contains? s part)
    (let ([n (string-length part)])
      (let loop ([i 0]) (and (fx<= (fx+ i n) (string-length s)) (or (string=? part (substring s i (fx+ i n))) (loop (fx+ i 1)))))))

  ;;; Columns

  (define kinds
    '(("smallint" . number) ("integer" . number) ("bigint" . number) ("numeric" . number) ("real" . number) ("double precision" . number)
      ("oid" . number) ("money" . number) ("boolean" . boolean) ("json" . json) ("jsonb" . json) ("bytea" . binary)
      ("date" . time) ("time without time zone" . time) ("time with time zone" . time) ("timestamp without time zone" . time)
      ("timestamp with time zone" . time) ("interval" . time)))

  ;; SQLite's rules of affinity, by which it reads a type somebody made up.
  (define (declared-kind type)
    (let ([type (string-upcase type)])
      (define (any? . parts) (exists (lambda (part) (contains? type part)) parts))
      (cond
        [(any? "BOOL") 'boolean]
        [(any? "JSON") 'json]
        [(any? "DATE" "TIME") 'time]
        [(any? "INT") 'number]
        [(any? "CHAR" "CLOB" "TEXT") 'text]
        [(any? "BLOB") 'binary]
        [(any? "REAL" "FLOA" "DOUB" "NUM" "DEC") 'number]
        [else 'text])))

  ;; number, text, time, boolean, enum, json or binary.
  (define (field-kind dialect f)
    (cond
      [(field-labels f) 'enum]
      [(eq? dialect 'sqlite) (declared-kind (or (field-type f) ""))]
      [(assoc (field-bind-type f) kinds) => cdr]
      [else 'text]))

  (define (field-choices dialect f)
    (or (field-labels f) (and (eq? dialect 'postgres) (eq? 'boolean (field-kind dialect f)) '("true" "false"))))

  (define short-types
    '(("bigint" . "int8") ("integer" . "int4") ("smallint" . "int2") ("boolean" . "bool") ("real" . "float4") ("double precision" . "float8")
      ("timestamp with time zone" . "timestamptz") ("timestamp without time zone" . "timestamp")
      ("time with time zone" . "timetz") ("time without time zone" . "time") ("character varying" . "varchar") ("character" . "char")
      ("bit varying" . "varbit")))

  ;; As PostgreSQL's users write it; a length stays, as in char(3).
  (define (field-short-type f) (short-type (or (field-type f) "")))

  (define (short-type type)
    (let* ([found (find (lambda (s) (starts-with? type (car s))) short-types)])
      (if found
          (let ([rest (substring type (string-length (car found)) (string-length type))])
            (if (or (string=? rest "") (memv (string-ref rest 0) '(#\( #\[))) (string-append (cdr found) rest) type))
          type)))

  ;;; Values

  (define (value-text kind v)
    (cond
      [(or (not v) (not (real-value? v))) ""]
      [(damaged? v) (utf8->string (damaged-bytes v))]
      [(bytevector? v) ""]
      [(number? v) (number->string v)]
      [(and (eq? kind 'boolean) (assoc v '(("t" . "true") ("f" . "false")))) => cdr]
      [else v]))

  ;; Letters that turn the text after them round or show nothing would
  ;; make a value look like another. Those that join or part the letters of
  ;; a script or an emoji belong to how it is written.
  (define (break-mark c)
    (case c
      [(#\tab) #\⇥]
      [(#\newline #\return #\page #\vtab #\x2028 #\x2029 #\x85) #\↵]
      [(#\nul) #\␀]
      [(#\x200B #\x2060 #\xFEFF #\xAD #\x61C #\x200E #\x200F #\x202A #\x202B #\x202C #\x202D #\x202E #\x2066 #\x2067 #\x2068 #\x2069) #\▯]
      [else #f]))

  (define (squeezed s)
    (let loop ([chars (string->list s)] [space? #t] [kept '()])
      (cond
        [(null? chars) (list->string (reverse (if (and (pair? kept) space?) (cdr kept) kept)))]
        [(char-whitespace? (car chars)) (loop (cdr chars) #t (if space? kept (cons #\space kept)))]
        [else (loop (cdr chars) #f (cons (car chars) kept))])))

  (define (one-line s) (list->string (map (lambda (c) (if (memv c '(#\newline #\return #\tab)) #\space c)) (string->list s))))

  (define (blank-edges s)
    (define n (string-length s))
    (let* ([first (let loop ([i 0]) (if (and (fx< i n) (char=? #\space (string-ref s i))) (loop (fx+ i 1)) i))]
           [last (let loop ([i n]) (if (and (fx> i first) (char=? #\space (string-ref s (fx- i 1)))) (loop (fx- i 1)) i))])
      (values first last)))

  ;; One line, with a letter for each of the value's: a line break would
  ;; end the row in the buffer's text, and a tab the cell.
  (define (cell-text kind v cut)
    (let* ([s (value-text kind v)] [n (string-length s)] [long? (and (not (bytevector? v)) (or cut (fx> n most-shown)))])
      (let-values ([(first last) (blank-edges s)])
        (let ([shown (make-string (fxmin n most-shown))])
          (do ([i 0 (fx+ i 1)]) ((fx= i (string-length shown)))
            (let ([c (string-ref s i)])
              (string-set! shown i
                (cond [(break-mark c)] [(and (char=? c #\space) (or (fx< i first) (fx>= i last))) #\·] [else c]))))
          (if long? (string-append shown "…") shown)))))

  (define (cell-word v cut)
    (cond
      [(not v) "NULL"]
      [(eq? v 'default) "default"]
      [(eq? v 'required) "required"]
      [(new-reference? v) (new-reference-name v)]
      [(equal? v "") "empty"]
      [(bytevector? v) (string-append "binary, " (size-text (or cut (bytevector-length v))))]
      [(damaged? v) "not UTF-8"]
      [cut (size-text cut)]
      [(and (string? v) (fx> (string-length v) long)) (size-text (bytevector-length (string->utf8 v)))]
      [else #f]))

  ;; Where a cell's text has a mark in place of the value's own letter, as
  ;; a list of (start . end).
  (define (cell-breaks kind v shown)
    (let* ([s (value-text kind v)] [n (fxmin (string-length s) (string-length shown))])
      (let loop ([i 0] [from #f] [found '()])
        (define (closed) (if from (cons (cons from i) found) found))
        (cond
          [(fx= i n) (reverse (closed))]
          [(char=? (string-ref s i) (string-ref shown i)) (loop (fx+ i 1) #f (closed))]
          [else (loop (fx+ i 1) (or from i) found)]))))

  (define (whole-text kind v) (value-text kind v))

  (define (hexadecimal bytes)
    (let ([s (make-string (fx* 2 (bytevector-length bytes)))] [digits "0123456789abcdef"])
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)) s)
        (let ([b (bytevector-u8-ref bytes i)])
          (string-set! s (fx* 2 i) (string-ref digits (fxsrl b 4)))
          (string-set! s (fx+ (fx* 2 i) 1) (string-ref digits (fxand b 15)))))))

  (define (quoted s)
    (if (exists (lambda (c) (memv c '(#\tab #\newline #\return #\"))) (string->list s))
        (string-append "\"" (apply string-append (map (lambda (c) (if (char=? c #\") "\"\"" (string c))) (string->list s))) "\"")
        s))

  ;; One value alone is copied as it is; among others a value with a tab,
  ;; a line break or a quotation mark is quoted as spreadsheets read it.
  (define (copied-text rows kinds)
    (define (text kind v)
      (cond [(not v) "NULL"] [(eq? v 'default) "DEFAULT"] [(new-reference? v) (new-reference-name v)] [(bytevector? v) (string-append "\\x" (hexadecimal v))] [else (value-text kind v)]))
    (if (and (pair? rows) (null? (cdr rows)) (null? (cdar rows)))
        (text (car kinds) (caar rows))
        (call-with-string-output-port
          (lambda (p)
            (for-each
              (lambda (row)
                (let loop ([row row] [kinds kinds] [first? #t])
                  (unless (null? row)
                    (unless first? (put-char p #\tab))
                    (put-string p (quoted (text (car kinds) (car row))))
                    (loop (cdr row) (cdr kinds) #f)))
                (put-char p #\newline))
              rows)))))

  ;;; Numbers and widths

  (define (grouped n)
    (let* ([s (number->string n)] [k (string-length s)])
      (let loop ([i 0] [acc '()])
        (if (fx= i k)
            (list->string (reverse acc))
            (loop (fx+ i 1)
              (cons (string-ref s i) (if (and (fx> i 0) (fx= 0 (fxmodulo (fx- k i) 3)) (char-numeric? (string-ref s (fx- i 1)))) (cons #\, acc) acc)))))))

  ;; An estimate's last figures say more than is known.
  (define (rounded-text n)
    (cond
      [(< n 1000) (number->string n)]
      [(< n 1000000) (let ([unit (expt 10 (max 0 (- (string-length (number->string n)) 2)))]) (grouped (* unit (round (/ n unit)))))]
      [else (format "~a M" (let ([x (/ (round (/ n 100000)) 10)]) (if (or (integer? x) (>= x 10)) (grouped (round x)) (number->string (inexact x)))))]))

  (define plural
    (case-lambda
      [(n one) (plural n one (string-append one "s"))]
      [(n one many) (string-append (grouped n) " " (if (= n 1) one many))]))

  (define (about-rows n) (format "about ~a ~a" (rounded-text n) (if (= n 1) "row" "rows")))

  (define (size-text n)
    (define (scaled divisor unit) (let ([x (/ n divisor)]) (if (< x 10) (format "~,1f ~a" (inexact x) unit) (format "~a ~a" (exact (round x)) unit))))
    (cond
      [(< n 1024) (format "~a B" n)]
      [(< n 1048576) (format "~a kB" (exact (round (/ n 1024))))]
      [(< n 1073741824) (scaled 1048576 "MB")]
      [else (scaled 1073741824 "GB")]))

  (define (wide? c) (or (char<=? #\x1100 c #\x115F) (char<=? #\x2E80 c #\xA4CF) (char<=? #\xAC00 c #\xD7A3) (char<=? #\xF900 c #\xFAFF)
                        (char<=? #\xFE30 c #\xFE6F) (char<=? #\xFF00 c #\xFF60) (char<=? #\x1F300 c #\x1FAFF)))

  (define (text-columns s)
    (let loop ([i 0] [n 0]) (if (fx= i (string-length s)) n (loop (fx+ i 1) (fx+ n (if (wide? (string-ref s i)) 2 1))))))

  ;; The same in the interface's font, whose digits and capitals are wider
  ;; than a letter of code, by which columns are measured.
  (define (text-letters s)
    (let loop ([i 0] [n 0])
      (if (fx= i (string-length s))
          (exact (ceiling (/ n 100)))
          (let ([c (string-ref s i)])
            (loop (fx+ i 1)
              (fx+ n (cond [(wide? c) 200] [(char<=? #\0 c #\9) 107] [(memv c '(#\W #\M #\m #\w #\@ #\%)) 135] [(char<=? #\A c #\Z) 118] [else 100])))))))

  (define narrowest 4)
  (define widest 120)

  ;; The room at both sides of a value, in letters.
  (define padding 3)

  (define (head-width f marks) (fx+ (fxmax (fx+ (text-letters (field-name f)) marks) (text-letters (field-short-type f))) padding))

  ;; texts are the cells' as shown with the words after them. marks is the
  ;; room the icons beside the name take, and after that of what follows
  ;; each value.
  (define (fitted-width f marks after texts most)
    (let ([content (fold-left (lambda (n s) (fxmax n (text-letters s))) 0 texts)])
      (fxmax (head-width f marks) (fxmin most (fx+ content after padding)))))

  (define (default-width kind f marks after texts)
    (fitted-width f marks after texts (cond [(eq? kind 'json) 40] [(and (eq? kind 'text) (not (equal? "uuid" (field-type f)))) 34] [else 44])))

  ;;; JSON

  ;; PostgreSQL has checked a json column's text and SQLite has not, so
  ;; text that turns out to be something else is given back as it was.
  ;; Read as tokens and not as values, a number keeps its digits and an
  ;; object the order and the repetition of its keys.
  (define (json-tokens s)
    (define n (string-length s))
    (define (string-end i)
      (cond [(fx>= i n) #f] [(char=? #\" (string-ref s i)) (fx+ i 1)] [(char=? #\\ (string-ref s i)) (string-end (fx+ i 2))] [else (string-end (fx+ i 1))]))
    (define (word-end i) (if (and (fx< i n) (not (memv (string-ref s i) '(#\{ #\} #\[ #\] #\, #\: #\" #\space #\tab #\newline #\return)))) (word-end (fx+ i 1)) i))
    (let loop ([i 0] [acc '()])
      (if (fx= i n)
          (reverse acc)
          (let ([c (string-ref s i)])
            (cond
              [(memv c '(#\space #\tab #\newline #\return)) (loop (fx+ i 1) acc)]
              [(memv c '(#\{ #\} #\[ #\] #\, #\:)) (loop (fx+ i 1) (cons (string c) acc))]
              [(char=? c #\") (let ([end (string-end (fx+ i 1))]) (and end (loop end (cons (substring s i end) acc))))]
              [else (let ([end (word-end i)]) (loop end (cons (substring s i end) acc)))])))))

  (define (balanced? tokens)
    (let loop ([tokens tokens] [open '()])
      (cond
        [(null? tokens) (null? open)]
        [(member (car tokens) '("{" "[")) (loop (cdr tokens) (cons (car tokens) open))]
        [(member (car tokens) '("}" "]"))
         (and (pair? open) (string=? (car open) (if (string=? (car tokens) "}") "{" "[")) (loop (cdr tokens) (cdr open)))]
        [else (loop (cdr tokens) open)])))

  (define (json-layout s)
    (let ([tokens (json-tokens s)])
      (if (not (and tokens (pair? tokens) (balanced? tokens)))
          s
          (call-with-string-output-port
            (lambda (p)
              (define (line depth) (put-char p #\newline) (put-string p (make-string (fx* 2 depth) #\space)))
              (let loop ([tokens tokens] [depth 0])
                (unless (null? tokens)
                  (let ([t (car tokens)] [rest (cdr tokens)])
                    (cond
                      [(and (member t '("{" "[")) (pair? rest) (member (car rest) '("}" "]")))
                       (put-string p t) (put-string p (car rest)) (loop (cdr rest) depth)]
                      [(member t '("{" "[")) (put-string p t) (line (fx+ depth 1)) (loop rest (fx+ depth 1))]
                      [(member t '("}" "]")) (line (fx- depth 1)) (put-string p t) (loop rest (fx- depth 1))]
                      [(string=? t ",") (put-string p t) (line depth) (loop rest depth)]
                      [(string=? t ":") (put-string p ": ") (loop rest depth)]
                      [else (put-string p t) (loop rest depth)])))))))))

  (define (json-compact s)
    (let ([tokens (json-tokens s)])
      (if (not (and tokens (pair? tokens) (balanced? tokens)))
          s
          (apply string-append (map (lambda (t) (cond [(string=? t ",") ", "] [(string=? t ":") ": "] [else t])) tokens)))))

  ;; Lists of (start end what), what being key, string, number or word.
  (define (json-colours s)
    (define n (string-length s))
    (define (string-end i)
      (cond [(fx>= i n) n] [(char=? #\" (string-ref s i)) (fx+ i 1)] [(char=? #\\ (string-ref s i)) (string-end (fx+ i 2))] [else (string-end (fx+ i 1))]))
    (define (key? i) (cond [(fx>= i n) #f] [(char-whitespace? (string-ref s i)) (key? (fx+ i 1))] [else (char=? #\: (string-ref s i))]))
    (define (while pred i) (if (and (fx< i n) (pred (string-ref s i))) (while pred (fx+ i 1)) i))
    (define (number-letter? c) (or (char<=? #\0 c #\9) (memv c '(#\- #\+ #\. #\e #\E))))
    (let loop ([i 0] [acc '()])
      (if (fx>= i n)
          (reverse acc)
          (let ([c (string-ref s i)])
            (cond
              [(char=? c #\") (let ([end (fxmin n (string-end (fx+ i 1)))]) (loop end (cons (list i end (if (key? end) 'key 'string)) acc)))]
              [(or (char<=? #\0 c #\9) (char=? c #\-)) (let ([end (while number-letter? i)]) (loop end (cons (list i end 'number) acc)))]
              [(char<=? #\a c #\z) (let ([end (while (lambda (c) (char<=? #\a c #\z)) i)]) (loop end (cons (list i end 'word) acc)))]
              [else (loop (fx+ i 1) acc)]))))))
