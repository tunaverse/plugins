(library (database pages)
  (export make-selection selection? selection-relation selection-order selection-terms selection-cut-length
          selection-with-order selection-with-terms selection-continues? selection-has-end?
          default-cut-length

          read-first read-last read-after read-before read-row
          count-rows estimate-rows read-value whole-values read-whole

          page? page-selection page-count page-rows page-columns page-value page-kind page-cut page-key page-version page-size
          page-first page-last page-more-before? page-more-after? page-of-rows)
  (import (chezscheme) (database rows) (database statement) (database driver) (database catalogue) (database terms))

  (define default-cut-length 1000)

  ;; What is read of a table: order is a list of (column . ascending?) and
  ;; terms the conditions, all of which a row meets.
  (define-record-type (selection new-selection selection?)
    (nongenerative)
    (sealed #t)
    (fields relation order terms cut-length))

  (define (check-order relation order)
    (unless (and (list? order) (for-all (lambda (o) (and (pair? o) (string? (car o)) (boolean? (cdr o)))) order))
      (assertion-violation 'make-selection "not a list of columns and directions" order))
    (for-each
      (lambda (o)
        (unless (relation-column-index relation (car o))
          (raise (failure-of 'missing #f (format "~a has no column ~a" (relation-name relation) (car o)) #f #f #f))))
      order))

  (define make-selection
    (case-lambda
      [(relation) (make-selection relation '() '())]
      [(relation order terms) (make-selection relation order terms default-cut-length)]
      [(relation order terms cut-length)
       (unless (relation? relation) (assertion-violation 'make-selection "not a relation" relation))
       (check-order relation order)
       (unless (and (list? terms) (for-all term? terms)) (assertion-violation 'make-selection "not a list of terms" terms))
       (unless (and (fixnum? cut-length) (fx> cut-length 0)) (assertion-violation 'make-selection "not a length" cut-length))
       (new-selection relation order terms cut-length)]))

  (define (selection-with-order s order) (make-selection (selection-relation s) order (selection-terms s) (selection-cut-length s)))
  (define (selection-with-terms s terms) (make-selection (selection-relation s) (selection-order s) terms (selection-cut-length s)))

  (define (identity-of relation) (or (relation-key relation) (relation-place relation)))

  ;; A page goes on from the last one only where rows can be told apart.
  ;; Of anything else, such as a view, more is read by reading all of it
  ;; again with a larger count.
  (define (selection-continues? s) (and (identity-of (selection-relation s)) #t))

  ;; What cannot be continued and has no order either has no last row.
  (define (selection-has-end? s) (or (selection-continues? s) (pair? (selection-order s))))

  ;;; The order of the rows

  ;; A column the rows are ordered by. alias names it in the rows once
  ;; read; cut? tells whether its value there may be cut.
  (define-record-type column-order
    (nongenerative)
    (sealed #t)
    (fields parts alias collation ascending? nullable? composite? type cut?))

  (define (field-alias i) (format "c~a" i))
  (define (hidden-alias i) (format "h~a" i))

  (define (collation-parts part)
    (if (key-part-collation part) (list " collate " (quote-name (key-part-collation part))) ""))

  (define (part-parts relation part) (list (field-parts relation (key-part-name part)) (collation-parts part)))

  (define (part-aliases relation)
    (let loop ([parts (or (identity-of relation) '())] [hidden 0])
      (cond
        [(null? parts) '()]
        [(key-part-index (car parts)) => (lambda (i) (cons (field-alias i) (loop (cdr parts) hidden)))]
        [else (cons (hidden-alias hidden) (loop (cdr parts) (fx+ hidden 1)))])))

  (define (in-parts? parts i) (exists (lambda (part) (eqv? i (key-part-index part))) (or parts '())))

  ;; A table's children may hold NULL where its own key does not.
  (define (can-be-null? relation i)
    (and (or (eq? 'children (relation-read-only relation)) (field-nullable? (relation-column relation i)))
         (not (in-parts? (relation-key relation) i))))

  (define (can-be-cut? relation i) (and (field-long? (relation-column relation i)) (not (in-parts? (identity-of relation) i))))

  ;; The columns asked for, then those that tell rows apart, in the last
  ;; one's direction, so that one comparison of rows serves all of them.
  (define (orders-of s)
    (define relation (selection-relation s))
    (define order (selection-order s))
    (define indexes (map (lambda (o) (relation-column-index relation (car o))) order))
    (define ascending? (or (null? order) (cdr (car (reverse order)))))
    (append
      (map (lambda (o i)
             (let ([f (relation-column relation i)])
               (make-column-order (field-parts relation (field-name f)) (field-alias i) "" (cdr o)
                 (can-be-null? relation i) (field-composite? f) (field-bind-type f)
                 (and (selection-continues? s) (can-be-cut? relation i)))))
           order indexes)
      (fold-right
        (lambda (part alias rest)
          (if (and (memv (key-part-index part) indexes) (not (key-part-collation part)))
              rest
              (let ([i (key-part-index part)])
                (cons (make-column-order (part-parts relation part) alias (collation-parts part) ascending? (and i (can-be-null? relation i))
                        (and i (field-composite? (relation-column relation i))) (key-part-type part) #f)
                      rest))))
        '() (or (identity-of relation) '()) (part-aliases relation))))

  (define (direction ascending?) (if ascending? "" " desc"))

  ;; A run of rows that one index can give: conditions all of its rows
  ;; meet, and the order they are read in.
  (define-record-type run (nongenerative) (sealed #t) (fields conditions order))

  (define (backwards orders)
    (map (lambda (o)
           (make-column-order (column-order-parts o) (column-order-alias o) (column-order-collation o) (not (column-order-ascending? o))
             (column-order-nullable? o) (column-order-composite? o) (column-order-type o) (column-order-cut? o)))
         orders))

  (define (is-null o) (list (column-order-parts o) (null-test (column-order-composite? o))))
  (define (not-null o) (list (column-order-parts o) (not-null-test (column-order-composite? o))))
  (define (value-of dialect o v) (bound v (and (eq? (dialect-name dialect) 'postgres) (column-order-type o))))

  (define (all-runs orders nulls-first? fixed)
    (if (and (pair? orders) (column-order-nullable? (car orders)))
        (let ([with (list (make-run (cons (not-null (car orders)) fixed) orders))]
              [without (all-runs (cdr orders) nulls-first? (cons (is-null (car orders)) fixed))])
          (if nulls-first? (append without with) (append with without)))
        (list (make-run fixed orders))))

  ;; The rows after a position, nearest first: a comparison of whole rows
  ;; where every column but the first is never NULL and all go one way, and
  ;; else column by column from the last. NULLs, which no comparison finds,
  ;; are a run of their own, after the others or before them.
  (define (runs-after dialect orders position nulls-first?)
    (let after ([orders orders] [position position] [fixed '()])
      (if (null? orders)
          '()
          (let ([o (car orders)] [v (car position)])
            (define up? (column-order-ascending? o))
            (define (comparison names found) (list "(" (join ", " names) ") " (if up? ">" "<") " (" (join ", " found) ")"))
            (define later-nulls
              (if (and (column-order-nullable? o) (not nulls-first?))
                  (all-runs (cdr orders) nulls-first? (cons (is-null o) fixed))
                  '()))
            (cond
              [(not v)
               (append (after (cdr orders) (cdr position) (cons (is-null o) fixed))
                 (if nulls-first? (list (make-run (cons (not-null o) fixed) orders)) '()))]
              [(for-all (lambda (o) (and (eq? up? (column-order-ascending? o)) (not (column-order-nullable? o)))) (cdr orders))
               (cons
                 (make-run
                   (cons (comparison (map column-order-parts orders) (map (lambda (o v) (value-of dialect o v)) orders position)) fixed)
                   orders)
                 later-nulls)]
              [else
               (append (after (cdr orders) (cdr position) (cons (list (column-order-parts o) " = " (value-of dialect o v)) fixed))
                 (list (make-run (cons (list (column-order-parts o) (if up? " > " " < ") (value-of dialect o v)) fixed) orders))
                 later-nulls)])))))

  ;; In a run that holds no NULL of its first column the order does not say
  ;; where they go, without which PostgreSQL would not use an index.
  (define (run-order-parts run nulls-first?)
    (let ([orders (run-order run)])
      (if (null? orders)
          ""
          (list " order by "
            (join ", "
              (cons (list (column-order-parts (car orders)) (direction (column-order-ascending? (car orders))))
                (map (lambda (o)
                       (list (column-order-parts o) (direction (column-order-ascending? o))
                         (cond [(not (column-order-nullable? o)) ""] [nulls-first? " nulls first"] [else " nulls last"])))
                     (cdr orders))))))))

  ;;; The statement

  (define (where conditions) (if (null? conditions) "" (list " where " (join " and " conditions))))

  (define (visible-indexes relation)
    (filter (lambda (i) (field-readable? (relation-column relation i))) (iota (vector-length (relation-columns relation)))))

  (define (hidden-parts relation)
    (filter (lambda (part) (not (key-part-index part))) (or (identity-of relation) '())))

  ;; SQLite carries long values whole through a sort, so there only what
  ;; the rows are ordered and told apart by is, and the rest is fetched for
  ;; the rows of the page. PostgreSQL carries references to them.
  (define (fetched-after? dialect s) (and (eq? (dialect-name dialect) 'sqlite) (selection-continues? s)))

  (define (order-indexes relation orders)
    (filter (lambda (i) (exists (lambda (o) (string=? (field-alias i) (column-order-alias o))) orders))
            (iota (vector-length (relation-columns relation)))))

  (define (inner-columns dialect s orders)
    (define relation (selection-relation s))
    (join ", "
      (append
        (map (lambda (i) (list (field-parts relation (field-name (relation-column relation i))) " as " (field-alias i)))
             (if (fetched-after? dialect s) (order-indexes relation orders) (visible-indexes relation)))
        (map (lambda (part i) (list (part-parts relation part) " as " (hidden-alias i)))
             (hidden-parts relation) (iota (length (hidden-parts relation))))
        (if (relation-versioned? relation) (list (list (field-parts relation "xmin") " as v")) '()))))

  (define (length-of dialect f text)
    (if (eq? (dialect-name dialect) 'postgres)
        (list "octet_length(" text ")")
        (list "case when typeof(" text ") in ('text', 'blob') then octet_length(" text ") end")))

  (define (text-of dialect f column)
    (if (or (eq? (dialect-name dialect) 'sqlite) (string=? (field-bind-type f) "bytea")) column (list column "::text")))

  (define (cut dialect f column n)
    (let ([text (text-of dialect f column)])
      (list "case when " (length-of dialect f text) " > " (number->string n) " then substr(" text ", 1, " (number->string n) ") else " text " end")))

  ;; What tells one long value from another once both are cut. The row's
  ;; version would not do: it is a transaction's number, which a server
  ;; restored from a copy gives out again.
  (define (fingerprint dialect text)
    (if (eq? (dialect-name dialect) 'sqlite)
        (list " || ':' || tuna_fingerprint(cast(" text " as blob))")
        (list " || ':' || md5(" text ")")))

  (define most-arguments 50)

  ;; The columns that were cut, each with its length in bytes, as one text:
  ;; a length for each column would take more room than the values.
  (define (cuts dialect relation column indexes n)
    (define (words parts)
      (if (<= (length parts) most-arguments)
          (list "concat_ws(' ', " (join ", " parts) ")")
          (let loop ([parts parts] [groups '()])
            (if (null? parts)
                (words (reverse groups))
                (let ([k (min most-arguments (length parts))])
                  (loop (list-tail parts k) (cons (list "nullif(" (words (list-head parts k)) ", '')") groups)))))))
    (if (null? indexes)
        "null"
        (words
          (map (lambda (i)
                 (let* ([f (relation-column relation i)] [text (text-of dialect f (column i))])
                   (list "case when " (length-of dialect f text) " > " (number->string n) " then '" (number->string i) ":' || octet_length(" text ")"
                     (fingerprint dialect text) " end")))
               indexes))))

  (define (outer-order rows orders)
    (join ", "
      (map (lambda (o)
             (list rows "." (column-order-alias o) (column-order-collation o) (direction (column-order-ascending? o)) (if (column-order-nullable? o) " nulls last" "")))
           orders)))

  ;; The table stands beside the page's rows, so it must not have their name.
  (define (page-alias relation) (if (string-ci=? "tuna_page" (relation-name relation)) "tuna_page_rows" "tuna_page"))

  ;; A place in the order needs the whole value of the columns ordered by,
  ;; so where one is cut the rows at either end bring it whole.
  (define (outer-columns dialect s orders)
    (define relation (selection-relation s))
    (define page (page-alias relation))
    (define n (selection-cut-length s))
    (define visible (visible-indexes relation))
    (define (column i)
      (if (fetched-after? dialect s)
          (field-parts relation (field-name (relation-column relation i)))
          (list page "." (field-alias i))))
    (join ", "
      (append
        (map (lambda (i) (if (can-be-cut? relation i) (cut dialect (relation-column relation i) (column i) n) (column i))) visible)
        (map (lambda (i) (list page "." (hidden-alias i))) (iota (length (hidden-parts relation))))
        (if (relation-versioned? relation) (list (list page ".v")) '())
        (list (cuts dialect relation column (filter (lambda (i) (can-be-cut? relation i)) visible) n))
        (map (lambda (o)
               (list "case when " page ".place <= 2 or " page ".place >= " page ".places - 1 then " page "." (column-order-alias o) " end"))
             (filter column-order-cut? orders)))))

  ;; The rows with their places in the page, counted here, where SQLite does
  ;; not have the long values to carry through it.
  (define (numbered orders rows)
    (if (exists column-order-cut? orders)
        (list "select tuna_rows.*, row_number() over (order by " (outer-order "tuna_rows" orders) ") as place, count(*) over () as places from (" rows ") tuna_rows")
        rows))

  ;; One statement, whatever the number of runs: each is asked for only
  ;; what those before it left over, so one that is not needed is not read.
  (define (page-statement dialect s runs orders nulls-first? conditions limit)
    (define relation (selection-relation s))
    (define page (page-alias relation))
    (define (select run limit)
      (list "select " (inner-columns dialect s orders) " from " (table-source dialect relation) (where (append conditions (run-conditions run)))
        (run-order-parts run nulls-first?) " limit " limit))
    (define (run-name i) (format "tuna_run_~a" i))
    (define fetched
      (if (fetched-after? dialect s)
          (list " cross join " (table-source dialect relation) " on "
            (join " and "
              (map (lambda (part alias) (list (part-parts relation part) " = " page "." alias)) (identity-of relation) (part-aliases relation))))
          ""))
    (define end (list ") " page fetched (if (pair? orders) (list " order by " (outer-order page orders)) "")))
    (if (null? (cdr runs))
        (list "select " (outer-columns dialect s orders) " from (" (numbered orders (select (car runs) (number->string limit))) end)
        (let ([numbers (iota (length runs))])
          (list "with "
            (join ", "
              (map (lambda (run i)
                     (list (run-name i) " as materialized ("
                       (select run
                         (list "(" (number->string limit) (map (lambda (j) (list " - (select count(*) from " (run-name j) ")")) (iota i)) ")"))
                       ")"))
                   runs numbers))
            " select " (outer-columns dialect s orders) " from ("
            (numbered orders (join " union all " (map (lambda (i) (list "select * from " (run-name i))) numbers))) end))))

  ;;; What comes back

  ;; hidden holds the parts of the key that are no column and the version.
  ;; cuts is a vector with a list of (index length . mark) for each row, or
  ;; #f where none of the page's values was cut.
  (define-record-type (page new-page page?)
    (nongenerative)
    (sealed #t)
    (fields selection rows columns hidden cuts first last more-before? more-after?))

  (define (page-count p) (rows-count (page-rows p)))

  ;; The rows of a statement's result, whose columns the selection's
  ;; relation lists.
  (define (page-of-rows s rows)
    (unless (selection? s) (assertion-violation 'page-of-rows "not a selection" s))
    (unless (fx= (vector-length (rows-columns rows)) (vector-length (relation-columns (selection-relation s))))
      (assertion-violation 'page-of-rows "not as many columns as the relation has" rows))
    (new-page s rows (list->vector (iota (vector-length (rows-columns rows)))) (empty-rows (vector)) #f #f #f #f #f))

  (define (page-size p) (fx+ (rows-size (page-rows p)) (rows-size (page-hidden p))))

  (define (split text separator)
    (let loop ([i 0] [start 0] [found '()])
      (cond
        [(fx= i (string-length text)) (reverse (cons (substring text start i) found))]
        [(char=? separator (string-ref text i)) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) found))]
        [else (loop (fx+ i 1) start found)])))

  (define (parse-cuts text)
    (if (or (not text) (string=? text ""))
        '()
        (map (lambda (word)
               (let ([parts (split word #\:)])
                 (cons* (string->number (car parts)) (string->number (cadr parts)) (and (pair? (cddr parts)) (caddr parts)))))
             (split text #\space))))

  (define (make-page s orders raw first count more-before? more-after?)
    (define relation (selection-relation s))
    (define visible (visible-indexes relation))
    (define width (length visible))
    (define hidden-count (length (hidden-parts relation)))
    (define cuts-at (+ width hidden-count (if (relation-versioned? relation) 1 0)))
    (define place-in-page (let ([v (make-vector (vector-length (relation-columns relation)) #f)])
                            (for-each (lambda (i at) (vector-set! v i at)) visible (iota width))
                            v))
    (define (position row)
      (let loop ([orders orders] [whole-at (+ cuts-at 1)])
        (if (null? orders)
            '()
            (let ([o (car orders)])
              (if (column-order-cut? o)
                  (cons (rows-ref raw row whole-at) (loop (cdr orders) (+ whole-at 1)))
                  (cons (rows-ref raw row (alias->place (column-order-alias o))) (loop (cdr orders) whole-at)))))))
    (define (alias->place alias)
      (let ([i (string->number (substring alias 1 (string-length alias)))])
        (if (char=? #\c (string-ref alias 0)) (vector-ref place-in-page i) (+ width i))))
    ;; Letters of more than one byte can make a value that is all there
    ;; longer than the limit in bytes.
    (define (really-cut row)
      (filter (lambda (c) (not (= (cadr c) (byte-length (rows-ref raw row (vector-ref place-in-page (car c)))))))
              (parse-cuts (rows-ref raw row cuts-at))))
    (let ([cuts (map (lambda (n) (really-cut (+ first n))) (iota count))])
      (new-page s (visible-rows raw first count width cuts place-in-page) place-in-page
        (rows-select raw first count (map (lambda (i) (+ width i)) (iota (- cuts-at width))))
        (and (exists pair? cuts) (list->vector cuts))
        (and (> count 0) (selection-continues? s) (position first)) (and (> count 0) (selection-continues? s) (position (+ first count -1)))
        more-before? more-after?)))

  ;; Where the server counts letters in bytes a cut can fall inside one.
  (define (visible-rows raw first count width cuts place-in-page)
    (define (cut-inside-letter? row i)
      (and (eq? 'damaged (rows-kind raw row i))
           (exists (lambda (c) (eqv? i (vector-ref place-in-page (car c)))) (list-ref cuts (- row first)))))
    (if (not (exists pair? cuts))
        (rows-select raw first count (iota width))
        (let ([b (make-rows-builder (list->vector (list-head (vector->list (rows-columns raw)) width)))])
          (do ([row first (+ row 1)]) ((= row (+ first count)) (builder-rows b))
            (do ([i 0 (+ i 1)]) ((= i width))
              (if (cut-inside-letter? row i)
                  (builder-add-whole-letters! b (damaged-bytes (rows-ref raw row i)))
                  (builder-add-cell! b raw row i)))))))

  (define (byte-length v)
    (cond
      [(string? v) (bytevector-length (string->utf8 v))]
      [(bytevector? v) (bytevector-length v)]
      [(damaged? v) (bytevector-length (damaged-bytes v))]
      [else 0]))

  (define (run-page link s runs orders nulls-first? conditions limit receive)
    (let* ([dialect (link-dialect link)] [raw #f]
           [conditions (append (map (lambda (t) (term-parts dialect (selection-relation s) t)) (selection-terms s)) conditions)])
      (when (null? (visible-indexes (selection-relation s)))
        (raise (failure-of 'denied #f (format "you may read no column of ~a" (relation-name (selection-relation s))) #f #f #f)))
      (link-run link (page-statement dialect s runs orders nulls-first? conditions limit)
        (lambda (rows) (set! raw (if raw (rows-append raw rows) rows)) #t))
      (receive raw)))

  (define (rows-append a b)
    (let ([builder (make-rows-builder (rows-columns a))])
      (define (add-all! rows)
        (do ([row 0 (fx+ row 1)]) ((fx= row (rows-count rows)))
          (do ([i 0 (fx+ i 1)]) ((fx= i (vector-length (rows-columns rows))))
            (builder-add-cell! builder rows row i))))
      (add-all! a)
      (add-all! b)
      (builder-rows builder)))

  (define (check who link s count)
    (unless (link? link) (assertion-violation who "not a link" link))
    (unless (selection? s) (assertion-violation who "not a selection" s))
    (unless (and (fixnum? count) (fx> count 0)) (assertion-violation who "not a number of rows" count)))

  ;; One row more than asked for is read, which tells whether there are
  ;; more.
  (define (read-forwards link s runs orders count more-before?)
    (run-page link s runs orders #f '() (+ count 1)
      (lambda (raw)
        (let ([n (min count (rows-count raw))])
          (make-page s orders raw 0 n more-before? (> (rows-count raw) count))))))

  (define (read-backwards link s runs orders count more-after?)
    (run-page link s runs orders #t '() (+ count 1)
      (lambda (raw)
        (let* ([more? (> (rows-count raw) count)] [first (if more? 1 0)])
          (make-page s orders raw first (- (rows-count raw) first) more? more-after?)))))


  (define (read-first link s count)
    (check 'read-first link s count)
    (let ([orders (orders-of s)])
      (read-forwards link s (all-runs orders #f '()) orders count #f)))

  (define (read-last link s count)
    (check 'read-last link s count)
    (unless (selection-has-end? s) (assertion-violation 'read-last "rows with no order and no key have no last one" s))
    (let ([orders (orders-of s)])
      (read-backwards link s (all-runs (backwards orders) #t '()) orders count #f)))

  (define (check-position who s position)
    (unless (selection-continues? s) (assertion-violation who "rows with no key cannot be continued" s))
    (unless (and (list? position) (= (length position) (length (orders-of s))))
      (assertion-violation who "not a position in this selection" position)))

  ;; The row a position was taken from need not be there any more.
  (define (read-after link s position count)
    (check 'read-after link s count)
    (check-position 'read-after s position)
    (let ([orders (orders-of s)])
      (read-forwards link s (runs-after (link-dialect link) orders position #f) orders count #t)))

  (define (read-before link s position count)
    (check 'read-before link s count)
    (check-position 'read-before s position)
    (let ([orders (orders-of s)])
      (read-backwards link s (runs-after (link-dialect link) (backwards orders) position #t) orders count #t)))

  (define (key-conditions dialect relation key)
    (let ([parts (identity-of relation)])
      (unless (and parts (list? key) (= (length key) (length parts)))
        (assertion-violation 'read-row "not a key of the table" key (relation-name relation)))
      (map (lambda (part v) (list (part-parts relation part) (if v (list " = " (bound v (key-part-type part))) " is null"))) parts key)))

  (define (read-row link s key)
    (check 'read-row link s 1)
    (let ([orders (orders-of s)])
      (run-page link s (list (make-run '() orders)) orders #f (key-conditions (link-dialect link) (selection-relation s) key) 1
        (lambda (raw) (make-page s orders raw 0 (rows-count raw) #t #t)))))

  (define (check-row who p row index)
    (unless (page? p) (assertion-violation who "not a page" p))
    (unless (and (fixnum? row) (fx<= 0 row) (fx< row (page-count p))) (assertion-violation who "not a row of the page" row))
    (unless (and (fixnum? index) (fx<= 0 index) (fx< index (vector-length (page-columns p))) (vector-ref (page-columns p) index))
      (assertion-violation who "not a column of the page" index)))

  ;; index counts the table's columns.
  (define (page-value p row index)
    (check-row 'page-value p row index)
    (rows-ref (page-rows p) row (vector-ref (page-columns p) index)))

  (define (page-kind p row index)
    (check-row 'page-kind p row index)
    (rows-kind (page-rows p) row (vector-ref (page-columns p) index)))

  ;; The value's whole length in bytes when only its start is here, else #f.
  (define (page-cut p row index)
    (check-row 'page-cut p row index)
    (let ([cuts (page-cuts p)])
      (and cuts (cond [(assv index (vector-ref cuts row)) => cadr] [else #f]))))

  ;; The values that name the row, of the key's columns or of the place in
  ;; a table without one; () where rows cannot be told apart.
  (define (page-key p row)
    (check-row 'page-key p row (car (visible-indexes (selection-relation (page-selection p)))))
    (let loop ([parts (or (identity-of (selection-relation (page-selection p))) '())] [hidden 0])
      (cond
        [(null? parts) '()]
        [(key-part-index (car parts)) => (lambda (i) (cons (page-value p row i) (loop (cdr parts) hidden)))]
        [else (cons (rows-ref (page-hidden p) row hidden) (loop (cdr parts) (fx+ hidden 1)))])))

  ;; What changes whenever a part of the row that is not here does: the
  ;; row's version in PostgreSQL, and a mark of each value that was cut.
  (define (page-version p row)
    (check-row 'page-version p row (car (visible-indexes (selection-relation (page-selection p)))))
    (let ([hidden (page-hidden p)])
      (cons
        (and (relation-versioned? (selection-relation (page-selection p)))
             (rows-ref hidden row (- (vector-length (rows-columns hidden)) 1)))
        (if (page-cuts p) (vector-ref (page-cuts p) row) '()))))

  (define (read-value link relation key index)
    (let* ([found #f] [dialect (link-dialect link)] [f (relation-column relation index)])
      (link-run link
        (list "select " (field-parts relation (field-name f)) " from " (table-source dialect relation)
          (where (key-conditions dialect relation key)))
        (lambda (rows) (when (> (rows-count rows) 0) (set! found (list (rows-ref rows 0 0)))) #t))
      (values (and found #t) (and found (car found)))))

  (define (whole-values link p row names)
    (define relation (selection-relation (page-selection p)))
    (map (lambda (name)
           (let ([i (relation-column-index relation name)])
             (if (page-cut p row i)
                 (let-values ([(there? v) (read-value link relation (page-key p row) i)])
                   (unless there? (raise (failure-of 'missing #f "the row is not there any more" #f #f #f)))
                   v)
                 (page-value p row i))))
         names))

  (define (read-whole link s receive)
    (unless (link? link) (assertion-violation 'read-whole "not a link" link))
    (unless (selection? s) (assertion-violation 'read-whole "not a selection" s))
    (let* ([dialect (link-dialect link)] [relation (selection-relation s)] [orders (orders-of s)])
      (link-run link
        (list "select " (join ", " (map (lambda (i) (field-parts relation (field-name (relation-column relation i)))) (visible-indexes relation)))
          (selection-source dialect s)
          (if (null? orders)
              ""
              (list " order by "
                (join ", " (map (lambda (o) (list (column-order-parts o) (direction (column-order-ascending? o)) (if (column-order-nullable? o) " nulls last" ""))) orders)))))
        receive)))

  (define (selection-source dialect s)
    (let ([relation (selection-relation s)])
      (list " from " (table-source dialect relation) (where (map (lambda (t) (term-parts dialect relation t)) (selection-terms s))))))

  (define (count-rows link s)
    (let ([n (vector-ref (car (link-query link "select count(*)" (selection-source (link-dialect link) s))) 0)])
      (if (string? n) (string->number n) n)))

  (define (estimate-rows link s)
    (cond
      [(null? (selection-terms s)) (read-estimate link (relation-schema (selection-relation s)) (relation-name (selection-relation s)))]
      [(eq? (dialect-name (link-dialect link)) 'sqlite) #f]
      [else
       (let ([plan (vector-ref (car (link-query link "explain (format json) select 1" (selection-source (link-dialect link) s))) 0)])
         (number-after plan "\"Plan Rows\": "))]))

  (define (number-after text words)
    (let ([n (string-length words)])
      (let loop ([i 0])
        (cond
          [(> (+ i n) (string-length text)) #f]
          [(string=? words (substring text i (+ i n)))
           (let digits ([j (+ i n)])
             (if (and (< j (string-length text)) (char-numeric? (string-ref text j))) (digits (+ j 1)) (string->number (substring text (+ i n) j))))]
          [else (loop (+ i 1))])))))
