#!tuna
(import (tuna) (test) (database formats) (database statement) (database rows) (database shown))

(define (column name kind) (make-output-column name kind #f))

(define (written format columns header? rows)
  (let-values ([(port got) (open-bytevector-output-port)])
    (let-values ([(row! end!) (make-row-writer 'test format port columns postgres-dialect "\"t\"" header? #f)])
      (for-each (lambda (row) (row! row #f)) rows)
      (end!)
      (utf8->string (got)))))

(test "tab-separated text quotes a value with a tab, a break or a quotation mark, and a text that reads NULL"
  (check-equal? "\"a\tb\"\tNULL\n\"say \"\"x\"\"\"\t\\x01ff\n"
    (written 'tsv (list (column "a" 'text) (column "b" 'binary)) #f '(("a\tb" #f) ("say \"x\"" #vu8(1 255)))))
  (check-equal? "NULL\t\"NULL\"\t\nt\tt\tf\n"
    (written 'tsv (list (column "a" 'boolean) (column "b" 'text) (column "c" 'boolean)) #f '((#f "NULL" "") ("t" "t" "f"))))
  (check-equal? "a\tb\n1\t2\n" (written 'tsv (list (column "a" 'number) (column "b" 'number)) #t '((1 2)))))

(test "CSV writes NULL as nothing and an empty string as two quotation marks, and leaves a cell starting = as it is"
  (check-equal? "n,e,f,x\n,\"\",=1+1,\"a,b\"\n\"say \"\"x\"\"\",\"l\nm\",\"r\r\",\\x00ff\n"
    (written 'csv (list (column "n" 'text) (column "e" 'text) (column "f" 'text) (column "x" 'text)) #t
      (list (list #f "" "=1+1" "a,b") (list "say \"x\"" "l\nm" "r\r" #vu8(0 255)))))
  (check-equal? "\"\\.\"\n" (written 'csv (list (column "a" 'text)) #f '(("\\."))))
  (check-equal? "\\.,a\n" (written 'csv (list (column "a" 'text) (column "b" 'text)) #f '(("\\." "a"))))
  (check-equal? "1.5,Inf,-Inf\n" (written 'csv (list (column "a" 'number) (column "b" 'number) (column "c" 'number)) #f '((1.5 +inf.0 -inf.0)))))

(test "Markdown escapes what would end a cell and tells NULL from a text that reads so"
  (check-equal? "| a | n |\n| --- | ---: |\n| x\\|y\\\\<br>z | NULL |\n| \"NULL\" | 2 |\n"
    (written 'markdown (list (column "a" 'text) (column "n" 'number)) #f (list (list "x|y\\\r\nz" #f) (list "NULL" 2)))))

(test "JSON tells null from an empty string, writes numbers, booleans and JSON as themselves, and anything else as a string"
  (check-equal? "[\n  {\"n\": 1.50, \"s\": \"\", \"b\": true, \"j\": {\"a\": [1, null]}, \"y\": \"\\\\x00ff\"},\n  {\"n\": \"NaN\", \"s\": null, \"b\": false, \"j\": \"{oops\", \"y\": \"a\\u0001\\n\\t\\\"\"}\n]\n"
    (written 'json (list (column "n" 'number) (column "s" 'text) (column "b" 'boolean) (column "j" 'json) (column "y" 'text)) #f
      (list (list "1.50" "" "t" "{\"a\": [1, null]}" #vu8(0 255)) (list "NaN" #f "f" "{oops" "a\x1;\n\t\""))))
  (check-equal? "[]\n" (written 'json (list (column "n" 'number)) #f '())))

(test "JSON is valid JSON only where it is one whole value"
  (for-each
    (lambda (text) (check-equal? (string-append "[\n  {\"j\": " text "}\n]\n") (written 'json (list (column "j" 'json)) #f (list (list text)))))
    '("1" "-1.5e+3" "\"a\\u00e9\"" "[]" "{}" "true" " { \"a\" : { \"b\" : [ ] } } "))
  (for-each
    (lambda (text) (check (not (string=? (string-append "[\n  {\"j\": " text "}\n]\n") (written 'json (list (column "j" 'json)) #f (list (list text)))))))
    '("01" "1." "+1" "{a:1}" "[1,]" "1 2" "\"a" "nul" "{\"a\":}" "")))

(test "INSERT names its columns, leaves out a default, and quotes as the database reads"
  (check-equal? "INSERT INTO \"t\" (a, b, \"C d\") VALUES (1, 'it''s', NULL);\nINSERT INTO \"t\" (b) VALUES ('x');\n"
    (written 'insert (list (make-output-column "a" 'number "integer") (column "b" 'text) (column "C d" 'text)) #f
      (list (list "1" "it's" #f) (list 'default "x" 'default))))
  (check-equal? "INSERT INTO \"t\" DEFAULT VALUES;\n" (written 'insert (list (column "a" 'number)) #f '((default)))))

(test "UPDATE sets the columns by the key"
  (let-values ([(port got) (open-bytevector-output-port)])
    (let-values ([(row! end!) (make-row-writer 'test 'update port (list (column "a" 'text)) postgres-dialect "\"t\"" #f #f)])
      (row! '(#f) (list (list "id" "5" "integer") (list "k" "x" "text")))
      (end!)
      (check-equal? "UPDATE \"t\" SET a = NULL WHERE id = 5 AND k = 'x';\n" (utf8->string (got))))))

(test "text that is not UTF-8 goes as its bytes in CSV, and JSON refuses it"
  (let-values ([(port got) (open-bytevector-output-port)])
    (let-values ([(row! end!) (make-row-writer 'test 'csv port (list (column "a" 'text)) postgres-dialect #f #f #f)])
      (row! (list (make-damaged #vu8(255 44))) #f)
      (end!)
      (check-equal? #vu8(34 255 44 34 10) (got))))
  (check-raises assertion-violation? (written 'json (list (column "a" 'text)) #f (list (list (make-damaged #vu8(255)))))))

(test "a default, a required value not given and a new row's key are written as no value in any format"
  (for-each
    (lambda (style)
      (for-each
        (lambda (v)
          (check-raises assertion-violation? (written style (list (column "a" 'text)) #f (list (list v)))))
        (list 'default 'required (make-new-reference "Ada"))))
    '(tsv csv markdown json))
  (check-raises assertion-violation? (written 'insert (list (column "a" 'text)) #f '((required))))
  (check-raises assertion-violation? (written 'insert (list (column "a" 'text)) #f (list (list (make-new-reference "Ada"))))))

(test "an UPDATE of a value set to its default says so in PostgreSQL, which SQLite cannot"
  (let-values ([(port got) (open-bytevector-output-port)])
    (let-values ([(row! end!) (make-row-writer 'test 'update port (list (column "a" 'text)) postgres-dialect "t" #f #f)])
      (row! '(default) (list (list "id" "5" "integer")))
      (end!)
      (check-equal? "UPDATE t SET a = DEFAULT WHERE id = 5;\n" (utf8->string (got)))))
  (let-values ([(port got) (open-bytevector-output-port)])
    (let-values ([(row! end!) (make-row-writer 'test 'update port (list (column "a" 'text)) sqlite-dialect "t" #f #f)])
      (check-raises assertion-violation? (row! '(default) (list (list "id" 5 #f)))))))

(test "a negative zero is quoted, since PostgreSQL reads -0 as the integer and then as 0"
  (check-equal? "INSERT INTO \"t\" (a, b) VALUES ('-0', -1.5);\n"
    (written 'insert (list (make-output-column "a" 'number "double precision") (make-output-column "b" 'number "double precision")) #f '(("-0" "-1.5")))))

(test "what a format cannot hold as it is, is said"
  (define (notes style columns row)
    (let-values ([(port got) (open-bytevector-output-port)])
      (let-values ([(row! end!) (make-row-writer 'test style port columns postgres-dialect "t" #f #f)])
        (row! row #f)
        (end!))))
  (check-equal? '() (notes 'csv (list (column "a" 'text)) '("x\ny")))
  (check-equal? '("Binary values are written in hexadecimal") (notes 'csv (list (column "a" 'binary)) (list #vu8(1))))
  (check-equal? '("Line breaks are written <br>") (notes 'markdown (list (column "a" 'text)) '("x\ny")))
  (check-equal? '("NaN and infinities are written as strings") (notes 'json (list (column "a" 'number)) '("NaN"))))

;; A write that fails keeps its bytes in the port, which holds the file open
;; and its room on a full disk. /dev/full is such a disk, where there is one.
(test "a file that cannot be written is let go of"
  (when (file-exists? "/dev/full")
    (let ([held #f])
      (check-raises i/o-error?
        (call-with-export-port "/dev/full" (lambda (port) (set! held port) (put-bytevector port (make-bytevector 100 65)))))
      (check (port-closed? held)))))
