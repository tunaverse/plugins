(library (database result-fields)
  (export result-relation unnamed-types with-types origin-keys)
  (import (chezscheme) (database rows) (database catalogue))

  ;; PostgreSQL's own types, which every server numbers alike.
  (define types
    '((16 . "boolean") (17 . "bytea") (18 . "\"char\"") (19 . "name") (20 . "bigint") (21 . "smallint") (23 . "integer") (25 . "text") (26 . "oid") (114 . "json") (142 . "xml")
      (700 . "real") (701 . "double precision") (790 . "money") (869 . "inet") (650 . "cidr") (1042 . "character") (1043 . "character varying") (1082 . "date")
      (1083 . "time without time zone") (1114 . "timestamp without time zone") (1184 . "timestamp with time zone") (1186 . "interval") (1266 . "time with time zone")
      (1700 . "numeric") (2205 . "regclass") (2278 . "void") (2950 . "uuid") (3802 . "jsonb") (1007 . "integer[]") (1009 . "text[]") (1016 . "bigint[]")))

  (define (known-type c) (and (column-type c) (cond [(assv (column-type c) types) => cdr] [else #f])))

  (define (field name type bind-type) (make-field name type bind-type #f #t #f #t #f #f #t #f #f #f))

  ;; Columns are told apart by their names, which a result may give twice.
  (define (names-apart names)
    (let loop ([names names] [done '()])
      (if (null? names)
          (reverse done)
          (loop (cdr names)
            (cons
              (let next ([name (car names)] [n 2]) (if (member name done) (next (format "~a (~a)" (car names) n) (fx+ n 1)) name))
              done)))))

  ;; SQLite types a value and not a column, so a column has the type that
  ;; all its values here have.
  (define (found-type rows i)
    (let loop ([row 0] [found #f])
      (if (fx= row (rows-count rows))
          (if found (string-upcase (symbol->string found)) "")
          (let ([kind (rows-kind rows row i)])
            (cond [(eq? kind 'null) (loop (fx+ row 1) found)] [(or (not found) (eq? kind found)) (loop (fx+ row 1) kind)] [else ""])))))

  ;; name is the statement's, and rows the first that came.
  (define (result-relation name rows postgres?)
    (let ([columns (vector->list (rows-columns rows))])
      (make-relation #f name 'result #f #f
        (list->vector
          (map (lambda (c name i)
                 (if postgres?
                     (let ([type (known-type c)]) (field name (if (eqv? -1 (column-modifier c)) (or type "") "") (or type "")))
                     (field name (found-type rows i) #f)))
            columns (names-apart (map column-name columns)) (iota (length columns))))
        #f #f #f '() #f #f)))

  ;; The types the server has to be asked the names of, as pairs of a type
  ;; and a modifier.
  (define (unnamed-types columns)
    (let loop ([columns (vector->list columns)] [found '()])
      (cond
        [(null? columns) (reverse found)]
        [else
         (let* ([c (car columns)] [pair (and (column-type c) (cons (column-type c) (or (column-modifier c) -1)))])
           (loop (cdr columns) (if (or (not pair) (and (known-type c) (fx= -1 (cdr pair))) (member pair found)) found (cons pair found))))])))

  ;; named pairs each of those with its name.
  (define (with-types r columns named)
    (define (name-of c) (cond [(assoc (cons (column-type c) (or (column-modifier c) -1)) named) => cdr] [else #f]))
    (make-relation #f (relation-name r) 'result #f #f
      (vector-map (lambda (f c) (let ([type (name-of c)]) (if type (field (field-name f) type (or (known-type c) type)) f))) (relation-columns r) columns)
      #f #f #f (relation-foreign-keys r) #f #f))

  ;; As a foreign key does, a result's column leads to a row: its own, in
  ;; the table it is from, where every column of that one's key is here.
  ;; columns has for each of the result's a pair of its table and what
  ;; names it there, or #f, and origins is what read-origins gave of those
  ;; tables.
  (define (origin-keys r columns origins)
    (define (place table column)
      (let loop ([columns columns] [i 0]) (cond [(null? columns) #f] [(equal? (cons table column) (car columns)) i] [else (loop (cdr columns) (fx+ i 1))])))
    (filter values
      (map (lambda (origin)
             (let* ([table (car origin)] [key (cadddr origin)] [places (map (lambda (part) (place table (car part))) key)])
               (and (for-all values places)
                    (make-foreign-key #f #f #f (map (lambda (i) (field-name (relation-column r i))) places) (cadr origin) (caddr origin) (map cdr key) #f #f))))
        origins))))
