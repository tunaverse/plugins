(library (database formats)
  (export make-output-column output-column-name make-row-writer value-alone format-extension call-with-export-port)
  (import (chezscheme) (database rows) (database statement) (database shown))

  (define-record-type output-column
    (nongenerative)
    (sealed #t)
    (fields name kind type))

  (define (format-extension style)
    (case style [(tsv) "tsv"] [(csv) "csv"] [(markdown) "md"] [(json) "json"] [(insert update) "sql"]))

  (define (call-with-export-port path proc)
    (let ([port (open-file-output-port path (file-options no-create) (buffer-mode block))] [written #f])
      (dynamic-wind
        void
        (lambda () (proc port) (flush-output-port port) (set! written (port-position port)) written)
        ;; A port whose flush failed keeps its bytes, fails to close and so
        ;; holds the file, and its room on a full disk, until Tuna exits.
        (lambda ()
          (unless written (clear-output-port port))
          (close-port port)))))

  ;; None of these is a value of the database, and as text each would be
  ;; read as one.
  (define (unset? v) (or (symbol? v) (new-reference? v)))

  (define (require-value! who column v)
    (when (unset? v)
      (assertion-violationf who "~a ~a, which is no value yet" (output-column-name column)
        (cond [(eq? v 'default) "takes its default"] [(eq? v 'required) "is required and not given"] [else "takes the key of a new row"]))))

  (define (flonum-text x special)
    (cond
      [(nan? x) (car special)]
      [(infinite? x) (if (> x 0) (cadr special) (caddr special))]
      [else (parameterize ([print-radix 10] [print-precision #f] [print-subnormal-precision #f]) (number->string x))]))

  (define (number-text v) (if (flonum? v) (flonum-text v '("NaN" "Inf" "-Inf")) (number->string v)))

  ;;; Bytes of one value, so that text that is not UTF-8 goes as it came

  (define (value-bytes v)
    (cond
      [(damaged? v) (damaged-bytes v)]
      [(bytevector? v) (string->utf8 (string-append "\\x" (hexadecimal v)))]
      [(number? v) (string->utf8 (number-text v))]
      [else (string->utf8 v)]))

  (define (value-alone who column v)
    (require-value! who column v)
    (cond
      [(not v) "NULL"]
      [(bytevector? v) (string-append "\\x" (hexadecimal v))]
      [(number? v) (number-text v)]
      [(damaged? v) (utf8->string (damaged-bytes v))]
      [else v]))

  (define (holds-byte? bytes wanted)
    (let loop ([i 0])
      (and (fx< i (bytevector-length bytes))
           (or (memv (bytevector-u8-ref bytes i) wanted) (loop (fx+ i 1))))))

  (define (replaced bytes replacement)
    (let-values ([(port got) (open-bytevector-output-port)])
      (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length bytes)))
        (let* ([b (bytevector-u8-ref bytes i)] [r (replacement b)])
          (if r (put-bytevector port (string->utf8 r)) (put-u8 port b))))
      (got)))

  (define (quoted bytes)
    (let-values ([(port got) (open-bytevector-output-port)])
      (put-u8 port 34)
      (put-bytevector port (replaced bytes (lambda (b) (and (fx= b 34) "\"\""))))
      (put-u8 port 34)
      (got)))

  (define null-bytes (string->utf8 "NULL"))

  ;; A text that reads NULL is quoted, so that it is not taken for NULL.
  (define (tsv-field v)
    (cond
      [(not v) null-bytes]
      [else
       (let ([bytes (value-bytes v)])
         (if (or (holds-byte? bytes '(9 10 13 34)) (equal? bytes null-bytes)) (quoted bytes) bytes))]))

  ;; As COPY writes CSV: NULL is nothing and an empty string is "". A lone
  ;; \. in the only column would end COPY's input.
  (define (csv-field v alone?)
    (cond
      [(not v) #vu8()]
      [else
       (let ([bytes (value-bytes v)])
         (if (or (fx= 0 (bytevector-length bytes)) (holds-byte? bytes '(44 34 10 13)) (and alone? (equal? bytes (string->utf8 "\\."))))
             (quoted bytes)
             bytes))]))

  (define (markdown-field v)
    (cond
      [(not v) null-bytes]
      [else
       (let* ([bytes (value-bytes v)]
              [bytes (if (equal? bytes null-bytes) (quoted bytes) bytes)]
              [bytes (replaced bytes (lambda (b) (case b [(92) "\\\\"] [(124) "\\|"] [else #f])))])
         (replaced (without-carriage-returns bytes) (lambda (b) (and (memv b '(10 13)) "<br>"))))]))

  ;; CR LF is one line break.
  (define (without-carriage-returns bytes)
    (let-values ([(port got) (open-bytevector-output-port)])
      (let ([n (bytevector-length bytes)])
        (do ([i 0 (fx+ i 1)]) ((fx= i n))
          (unless (and (fx= (bytevector-u8-ref bytes i) 13) (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10))
            (put-u8 port (bytevector-u8-ref bytes i)))))
      (got)))

  ;;; JSON

  (define (json-string s)
    (let-values ([(port got) (open-string-output-port)])
      (put-char port #\")
      (string-for-each
        (lambda (c)
          (case c
            [(#\") (put-string port "\\\"")]
            [(#\\) (put-string port "\\\\")]
            [(#\newline) (put-string port "\\n")]
            [(#\return) (put-string port "\\r")]
            [(#\tab) (put-string port "\\t")]
            [else (if (char<? c #\space)
                      (begin (put-string port "\\u") (put-string port (hex4 (char->integer c))))
                      (put-char port c))]))
        s)
      (put-char port #\")
      (got)))

  (define (hex4 n)
    (let ([s (number->string n 16)]) (string-append (make-string (fx- 4 (string-length s)) #\0) s)))

  (define (json-value-end s i)
    (define n (string-length s))
    (define (space i) (if (and (fx< i n) (memv (string-ref s i) '(#\space #\tab #\newline #\return))) (space (fx+ i 1)) i))
    (define (at? i c) (and (fx< i n) (char=? c (string-ref s i))))
    (define (digit? i) (and (fx< i n) (char<=? #\0 (string-ref s i) #\9)))
    (define (digits i) (if (digit? i) (digits (fx+ i 1)) i))
    (define (word w)
      (lambda (i) (let ([end (fx+ i (string-length w))]) (and (fx<= end n) (string=? w (substring s i end)) end))))
    (define (string-end i)
      (and (at? i #\")
           (let loop ([i (fx+ i 1)])
             (cond
               [(fx>= i n) #f]
               [(at? i #\") (fx+ i 1)]
               [(at? i #\\)
                (let ([c (and (fx< (fx+ i 1) n) (string-ref s (fx+ i 1)))])
                  (cond
                    [(memv c '(#\" #\\ #\/ #\b #\f #\n #\r #\t)) (loop (fx+ i 2))]
                    [(and (eqv? c #\u) (fx<= (fx+ i 6) n)
                          (for-all (lambda (k) (let ([h (string-ref s k)]) (or (char-numeric? h) (memv (char-downcase h) '(#\a #\b #\c #\d #\e #\f)))))
                                   (list (fx+ i 2) (fx+ i 3) (fx+ i 4) (fx+ i 5))))
                     (loop (fx+ i 6))]
                    [else #f]))]
               [(char<? (string-ref s i) #\space) #f]
               [else (loop (fx+ i 1))]))))
    (define (number-end i)
      (let* ([i (if (at? i #\-) (fx+ i 1) i)]
             [i (cond [(at? i #\0) (fx+ i 1)] [(digit? i) (digits i)] [else #f])]
             [i (and i (if (at? i #\.) (and (digit? (fx+ i 1)) (digits (fx+ i 1))) i))])
        (and i
             (if (or (at? i #\e) (at? i #\E))
                 (let ([k (if (or (at? (fx+ i 1) #\+) (at? (fx+ i 1) #\-)) (fx+ i 2) (fx+ i 1))])
                   (and (digit? k) (digits k)))
                 i))))
    (define (members i close key?)
      (let ([i (space i)])
        (if (at? i close)
            (fx+ i 1)
            (let loop ([i i])
              (let* ([i (if key?
                            (let* ([end (string-end (space i))] [colon (and end (space end))])
                              (and colon (at? colon #\:) (fx+ colon 1)))
                            i)]
                     [end (and i (value (space i)))]
                     [next (and end (space end))])
                (cond
                  [(not next) #f]
                  [(at? next #\,) (loop (space (fx+ next 1)))]
                  [(at? next close) (fx+ next 1)]
                  [else #f]))))))
    (define (value i)
      (cond
        [(fx>= i n) #f]
        [(at? i #\{) (members (fx+ i 1) #\} #t)]
        [(at? i #\[) (members (fx+ i 1) #\] #f)]
        [(at? i #\") (string-end i)]
        [(at? i #\t) ((word "true") i)]
        [(at? i #\f) ((word "false") i)]
        [(at? i #\n) ((word "null") i)]
        [else (number-end i)]))
    (let ([end (value (space i))]) (and end (space end))))

  (define (json-value? s) (eqv? (json-value-end s 0) (string-length s)))

  (define (json-number? s)
    (and (fx> (string-length s) 0)
         (let ([c (string-ref s 0)]) (or (char=? c #\-) (char<=? #\0 c #\9)))
         (json-value? s)))

  (define (json-field who column dialect v)
    (define kind (output-column-kind column))
    (require-value! who column v)
    (cond
      [(not v) "null"]
      [(damaged? v) (assertion-violationf who "~a is not UTF-8, which JSON cannot hold; CSV keeps its bytes" (output-column-name column))]
      [(flonum? v) (if (or (nan? v) (infinite? v)) (json-string (flonum-text v '("NaN" "Infinity" "-Infinity"))) (number-text v))]
      [(number? v) (number->string v)]
      [(bytevector? v) (json-string (string-append "\\x" (hexadecimal v)))]
      [(and (eq? dialect postgres-dialect) (eq? kind 'number) (json-number? v)) v]
      [(and (eq? dialect postgres-dialect) (eq? kind 'boolean) (member v '("t" "true"))) "true"]
      [(and (eq? dialect postgres-dialect) (eq? kind 'boolean) (member v '("f" "false"))) "false"]
      [(and (eq? kind 'json) (json-value? v)) v]
      [else (json-string v)]))

  ;;; Statements

  (define (literal who column dialect v)
    (require-value! who column v)
    (statement-text dialect (bound v (output-column-type column))))

  (define (joined separator strings)
    (if (null? strings)
        ""
        (fold-left (lambda (all s) (string-append all separator s)) (car strings) (cdr strings))))

  (define (insert-line who dialect table overriding? columns values)
    (let ([given (filter (lambda (p) (not (eq? (cdr p) 'default))) (map cons columns values))])
      (if (null? given)
          (string-append "INSERT INTO " table " DEFAULT VALUES;\n")
          (string-append
            "INSERT INTO " table " (" (joined ", " (map (lambda (p) (written-name dialect (output-column-name (car p)))) given)) ")"
            (if overriding? " OVERRIDING SYSTEM VALUE" "")
            " VALUES (" (joined ", " (map (lambda (p) (literal who (car p) dialect (cdr p))) given)) ");\n"))))

  (define (update-line who dialect table columns values key)
    (string-append
      "UPDATE " table " SET "
      (joined ", "
        (map (lambda (c v)
               (string-append (written-name dialect (output-column-name c)) " = "
                 (cond
                   [(not (eq? v 'default)) (literal who c dialect v)]
                   [(eq? dialect postgres-dialect) "DEFAULT"]
                   [else (assertion-violationf who "~a is set to its default, which SQLite's UPDATE cannot write" (output-column-name c))])))
          columns values))
      " WHERE "
      (joined " AND "
        (map (lambda (part)
               (let ([name (written-name dialect (car part))])
                 (if (cadr part)
                     (string-append name " = " (statement-text dialect (bound (cadr part) (caddr part))))
                     (string-append name " IS NULL"))))
             key))
      ";\n"))

  ;;; The writer

;; Returns two procedures: one writes a row from its values and, for
  ;; update, its key; the other ends the text and returns what is to be said
  ;; of values the format could not hold as they are.
  (define (make-row-writer who style port columns dialect table header? overriding?)
    (define written 0)
    (define notes '())
    (define (note! text) (unless (member text notes) (set! notes (cons text notes))))
    (define (ended) (reverse notes))
    (define (held v)
      (when (bytevector? v) (note! "Binary values are written in hexadecimal"))
      v)
    (define alone? (fx= 1 (length columns)))
    (define (put . parts)
      (for-each (lambda (p) (put-bytevector port (if (string? p) (string->utf8 p) p))) parts))
    (define (line fields separator)
      (let loop ([fields fields] [first? #t])
        (unless (null? fields)
          (unless first? (put separator))
          (put (car fields))
          (loop (cdr fields) #f)))
      (put "\n"))
    (define names (map output-column-name columns))
    (define (markdown-line fields)
      (put "| ")
      (let loop ([fields fields] [first? #t])
        (unless (null? fields)
          (unless first? (put " | "))
          (put (car fields))
          (loop (cdr fields) #f)))
      (put " |\n"))
    (define (values-held row)
      (for-each (lambda (c v) (require-value! who c v) (held v)) columns row)
      row)
    (case style
      [(tsv)
       (when header? (line (map tsv-field names) "\t"))
       (values (lambda (row key) (line (map tsv-field (values-held row)) "\t")) ended)]
      [(csv)
       (when header? (line (map (lambda (n) (csv-field n alone?)) names) ","))
       (values (lambda (row key) (line (map (lambda (v) (csv-field v alone?)) (values-held row)) ",")) ended)]
      [(markdown)
       (markdown-line (map markdown-field names))
       (markdown-line (map (lambda (c) (if (eq? 'number (output-column-kind c)) "---:" "---")) columns))
       (values
         (lambda (row key)
           (for-each (lambda (v) (when (and (string? v) (or (holds-char? v #\newline) (holds-char? v #\return))) (note! "Line breaks are written <br>"))) row)
           (markdown-line (map markdown-field (values-held row))))
         ended)]
      [(json)
       (put "[")
       (values
         (lambda (row key)
           (let ([members (map (lambda (c v)
                                 (when (not-finite? c dialect v) (note! "NaN and infinities are written as strings"))
                                 (string-append (json-string (output-column-name c)) ": " (json-field who c dialect (held v))))
                            columns row)])
             (put (if (fx= written 0) "\n  {" ",\n  {") (joined ", " members) "}")
             (set! written (fx+ written 1))))
         (lambda () (put (if (fx= written 0) "]\n" "\n]\n")) (ended)))]
      [(insert)
       (values (lambda (row key) (put (insert-line who dialect table overriding? columns row))) ended)]
      [(update)
       (values (lambda (row key) (put (update-line who dialect table columns row key))) ended)]))

  (define (holds-char? s wanted) (exists (lambda (c) (char=? c wanted)) (string->list s)))

  (define (not-finite? column dialect v)
    (or (and (flonum? v) (or (nan? v) (infinite? v)))
        (and (eq? dialect postgres-dialect) (eq? 'number (output-column-kind column)) (member v '("NaN" "Infinity" "-Infinity")) #t))))
