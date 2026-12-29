(library (database stored)
  (export read-stored)
  (import (chezscheme) (database statement) (database driver) (database catalogue))

  (define (one-value link . parts) (vector-ref (car (apply link-query link parts)) 0))

  ;; seen is the value the cell has, or #f: in a column without a type a
  ;; number stays one.
  (define (read-stored link relation index text seen)
    (unless (link? link) (assertion-violation 'read-stored "not a link" link))
    (unless (relation? relation) (assertion-violation 'read-stored "not a relation" relation))
    (unless (string? text) (assertion-violation 'read-stored "not a string" text))
    (if (eq? 'postgres (dialect-name (link-dialect link)))
        (values (postgres-stored link (relation-column relation index) text) #f)
        (sqlite-stored link relation index text seen)))

  (define cut-by-casts '("character varying" "bpchar" "\"bit\"" "bit varying"))

  ;; A cast cuts a text that is too long for these types, which an UPDATE
  ;; refuses. Read out of a JSON object it is refused as well.
  (define (postgres-stored link f text)
    (define shown (if (and (field-long? f) (not (string=? "bytea" (field-bind-type f)))) "::text" ""))
    (if (member (field-bind-type f) cut-by-casts)
        (one-value link "select v" shown " from json_to_record(json_build_object('v', " (bound text "text") ")) as x(v " (field-type f) ")")
        (one-value link "select " (bound text (field-bind-type f)) "::" (field-type f) shown)))

  (define (affinity->type affinity)
    (cdr (assq affinity '((integer . "integer") (real . "real") (numeric . "numeric") (text . "text") (none . "blob")))))

  (define (class v) (cond [(string? v) 'text] [(flonum? v) 'real] [(bytevector? v) 'blob] [else 'integer]))

  (define (strict? link relation)
    (let ([rows (link-query link "select strict from pragma_table_list where schema = " (bound (relation-schema relation) #f) " and name = " (bound (relation-name relation) #f))])
      (and (pair? rows) (eqv? 1 (vector-ref (car rows) 0)))))

  ;; One declared INTEGER PRIMARY KEY takes nothing but integers.
  (define (numbers-rows? link relation f)
    (define here (list "(" (bound (relation-name relation) #f) ", " (bound (relation-schema relation) #f) ")"))
    (and (string-ci=? "integer" (field-type f))
         (equal? (list (vector (field-name f))) (link-query link "select name from pragma_table_xinfo" here " where pk > 0"))
         (null? (link-query link "select 1 from pragma_index_list" here " where origin = 'pk'"))))

  ;; A temporary table of the column's type has it converted as the real
  ;; one would, and is taken back. It has the table's name for the sake of
  ;; the message when the value is refused.
  (define (converted link relation f type strict? text)
    (define table (list "temp." (quote-name (relation-name relation))))
    (define (run! . parts) (link-run link parts))
    (dynamic-wind
      (lambda () (run! "savepoint tuna_stored"))
      (lambda ()
        (run! "create temp table " (quote-name (relation-name relation)) " (" (quote-name (field-name f)) " " type ")" (if strict? " strict" ""))
        (run! "insert into " table " values (" (bound text #f) ")")
        (one-value link "select " (quote-name (field-name f)) " from " table))
      (lambda ()
        (link-run-uncancelled link "rollback to savepoint tuna_stored")
        (link-run-uncancelled link "release savepoint tuna_stored"))))

  (define (holds? type . parts)
    (let ([type (string-upcase type)])
      (exists
        (lambda (part)
          (let ([n (string-length part)])
            (let loop ([i 0]) (and (fx<= (fx+ i n) (string-length type)) (or (string=? part (substring type i (fx+ i n))) (loop (fx+ i 1)))))))
        parts)))

  ;; Dates, JSON and much else are kept as text in columns that SQLite has
  ;; take numbers, so of those only a type that names a number, or a number
  ;; that was there, makes text the wrong one.
  (define (misfit f stored seen)
    (let ([kind (class stored)] [number? (or (flonum? seen) (integer? seen))])
      (case (field-bind-type f)
        [(integer) (and (not (eq? kind 'integer)) kind)]
        [(real) (and (eq? kind 'text) kind)]
        [(numeric) (and (eq? kind 'text) (or number? (holds? (field-type f) "NUM" "DEC" "BOOL")) kind)]
        [(none) (and (eq? kind 'text) number? kind)]
        [else #f])))

  (define (sqlite-stored link relation index text seen)
    (let* ([f (relation-column relation index)] [affinity (field-bind-type f)] [strict? (strict? link relation)])
      (define (as type) (converted link relation f type strict? text))
      (define stored
        (cond
          [(numbers-rows? link relation f) (converted link relation f "integer primary key" #f text)]
          [(and (or (eq? affinity 'none) (and strict? (string-ci=? "any" (field-type f)))) (or (flonum? seen) (integer? seen)))
           (let ([v (converted link relation f "numeric" #f text)]) (if (string? v) text v))]
          [strict? (as (field-type f))]
          [else (as (affinity->type affinity))]))
      (values stored (misfit f stored seen)))))
