#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database rows) (database terms) (database pages) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database paging")

;; Both databases hold the same rows, and what a page reads is compared
;; with one ordinary query over all of them.
(define file (string-append (getenv "HOME") "/paging.db"))
(database-test/server:make-sqlite! file)

(define databases
  (list
    (list 'postgres "public" (database-test/server:open-postgres "paging" 'sql) (database-test/server:open-postgres "paging" 'rows))
    (list 'sqlite "main" (database-test/server:open-sqlite file 'sql) (database-test/server:open-sqlite file 'rows))))

(define (on-both proc) (for-each (lambda (d) (apply proc d)) databases))

(define (texts parts) (if (string? parts) parts (apply string-append parts)))

(define (execute! writer . statements) (for-each (lambda (s) (link-run writer (texts s))) statements))

(define (as-text v) (if (number? v) (number->string v) v))

(define (first-values rows) (map (lambda (r) (as-text (vector-ref r 0))) rows))

(define (ids p columns)
  (map (lambda (row) (format "~{~a~^/~}" (map (lambda (i) (page-value p row i)) columns))) (iota (page-count p))))

(define (walk-forwards reader s size columns)
  (let loop ([p (read-first reader s size)] [found '()])
    (let ([found (append found (ids p columns))])
      (if (page-more-after? p) (loop (read-after reader s (page-last p) size) found) found))))

(define (walk-backwards reader s size columns)
  (let loop ([p (read-last reader s size)] [found '()])
    (let ([found (append (ids p columns) found)])
      (if (page-more-before? p) (loop (read-before reader s (page-first p) size) found) found))))

(define (check-order writer reader relation order sql columns)
  (let ([whole (first-values (link-query writer sql))] [s (make-selection relation order '())])
    (check-equal? whole (walk-forwards reader s 7 columns))
    (check-equal? whole (walk-backwards reader s 7 columns))
    (for-each
      (lambda (size)
        (check-equal? whole (walk-forwards reader s size columns)))
      (list 1 (length whole) (+ 1 (length whole)) 1000))))

(define (random-data n)
  (map (lambda (i) (list (and (> (random 5) 0) (random 12)) (and (> (random 4) 0) (random 3)) i)) (map add1 (iota n))))

(define (insert-values table rows)
  (string-append "insert into " table " values "
    (apply string-append
      (cdr (apply append
             (map (lambda (row) (list ", " (format "(~{~a~^, ~})" (map (lambda (v) (or v "null")) row)))) rows))))))

(random-seed 7)

(test "pages from either end are the whole order, with NULLs last, ties, and one or two columns either way"
  (let ([data (random-data 150)])
    (on-both
      (lambda (name schema writer reader)
        (execute! writer "create table t (a int, b int, id int primary key)" (insert-values "t" data))
        (let ([relation (read-relation reader schema "t")])
          (check-order writer reader relation '() "select id from t order by id" '(2))
          (for-each
            (lambda (up?)
              (let ([d (if up? "asc" "desc")])
                (check-order writer reader relation (list (cons "id" up?)) (format "select id from t order by id ~a" d) '(2))
                (check-order writer reader relation (list (cons "a" up?)) (format "select id from t order by a ~a nulls last, id ~a" d d) '(2))
                (for-each
                  (lambda (up-too?)
                    (let ([e (if up-too? "asc" "desc")])
                      (check-order writer reader relation (list (cons "a" up?) (cons "b" up-too?))
                        (format "select id from t order by a ~a nulls last, b ~a nulls last, id ~a" d e e) '(2))
                      (check-order writer reader relation (list (cons "id" up?) (cons "b" up-too?))
                        (format "select id from t order by id ~a" d) '(2))))
                  '(#t #f))))
            '(#t #f)))))))

(test "a key of several columns, and one that is not the primary key, continues too"
  (on-both
    (lambda (name schema writer reader)
      (execute! writer
        "create table pair (x int not null, y varchar(10) not null, v int, primary key (x, y))"
        (insert-values "pair" (apply append (map (lambda (x) (map (lambda (y) (list x (format "'~a'" y) (random 4))) '("a" "b" "Z" "é"))) (iota 9))))
        "create table coded (code varchar(10) not null unique, n int)"
        (insert-values "coded" (map (lambda (i) (list (format "'c~a'" (- 90 i)) (mod i 5))) (iota 40))))
      (let ([pair (read-relation reader schema "pair")] [coded (read-relation reader schema "coded")])
        (check-equal? '("x" "y") (map key-part-name (relation-key pair)))
        (check-equal? '("code") (map key-part-name (relation-key coded)))
        (check-order writer reader pair '(("v" . #f)) "select x || '/' || y from pair order by v desc nulls last, x desc, y desc" '(0 1))
        (check-order writer reader coded '(("n" . #t)) "select code from coded order by n nulls last, code" '(0))))))

(define (postgres proc) (apply proc (cdar databases)))
(define (sqlite proc) (apply proc (cdadr databases)))

(test "PostgreSQL's types keep their order from page to page"
  (postgres
    (lambda (schema writer reader)
      (execute! writer
        "create type mood as enum ('sad', 'ok', 'happy')"
        "create collation nocase (provider = icu, locale = 'und-u-ks-level2', deterministic = false)"
        "create table kinds (id int primary key, f float8, r real, n numeric(12,4), b bool, d timestamptz, m mood, y bytea, u uuid, a int[], c char(6), i inet, w text collate nocase, v varchar(9), \"Odd \"\"name\" text, g numeric generated always as (n * 2) stored)"
        "insert into kinds select i,
           case i % 7 when 0 then 'NaN' when 1 then null when 2 then '-Infinity' else (i % 5) / 3.0 end, case when i % 6 > 0 then (i % 9) / 7.0 end,
           case when i % 5 > 0 then (i % 8) * 1.25 end, case i % 3 when 0 then true when 1 then false end,
           case when i % 4 > 0 then timestamptz '2026-01-01 00:00:00.123456+00' + (i % 6) * interval '1.000001 s' end,
           (array['sad', 'ok', 'happy', null])[i % 4 + 1]::mood, case when i % 5 > 0 then decode(lpad(to_hex(i % 11), 2, '0'), 'hex') end,
           case when i % 9 > 0 then md5((i % 7)::text)::uuid end, case when i % 6 > 0 then array[i % 3, null, i % 2] end,
           case when i % 5 > 0 then 'c' || i % 6 end, case when i % 5 > 0 then ('10.0.' || i % 6 || '.0/24')::inet end,
           (array['a', 'A', 'b', 'B', null, 'é', 'É'])[i % 7 + 1], case when i % 5 > 0 then 'v' || i % 6 end, case when i % 5 > 0 then 'o' || i % 6 end
         from generate_series(1, 120) i")
      (let ([relation (read-relation reader schema "kinds")])
        (vector-for-each
          (lambda (f)
            (for-each
              (lambda (up?)
                (let ([d (if up? "asc" "desc")])
                  (check-order writer reader relation (list (cons (field-name f) up?))
                    (list "select id from kinds order by \"" (if (string=? (field-name f) "Odd \"name") "Odd \"\"name" (field-name f)) "\" " d " nulls last, id " d) '(0))))
              '(#t #f)))
          (relation-columns relation))))))

(test "a column of SQLite with values of every type keeps their order, and its own collation"
  (sqlite
    (lambda (schema writer reader)
      (execute! writer
        "create table mixed (id integer primary key, v, i integer, t text collate nocase, r real)"
        "with recursive n(i) as (values (1) union all select i + 1 from n where i < 160)
         insert into mixed select i,
           case i % 11 when 0 then null when 1 then i % 3 when 2 then (i % 5) / 2.0 when 3 then 'x' || i % 4 when 4 then char(233) when 5 then x'00ff'
                       when 6 then cast(x'ff41' as text) when 7 then '5' when 8 then 5 when 9 then cast(x'ff40' as text) else x'35' end,
           case i % 6 when 0 then null when 1 then 'abc' when 2 then 9007199254740993 when 3 then 9007199254740992.0 else i % 4 end,
           case i % 5 when 0 then null when 1 then 'a' when 2 then 'A' when 3 then 'b' else 'B' end, i % 4 from n")
      (let ([relation (read-relation reader schema "mixed")])
        (for-each
          (lambda (column)
            (for-each
              (lambda (up?)
                (let ([d (if up? "asc" "desc")])
                  (check-order writer reader relation (list (cons column up?))
                    (format "select id from mixed order by ~a ~a nulls last, id ~a" column d d) '(0))))
              '(#t #f)))
          '("v" "i" "t" "r"))))))

(test "a table with no key continues by where its rows are, a partitioned one by partition too"
  (postgres
    (lambda (schema writer reader)
      (execute! writer
        "create table loose (n int, v text)" "insert into loose select i % 6, 'r' || i from generate_series(1, 60) i"
        "create table parted (d int, v text) partition by range (d)"
        "create table parted_1 partition of parted for values from (0) to (30)" "create table parted_2 partition of parted for values from (30) to (100)"
        "insert into parted select i, 'r' || i from generate_series(0, 59) i")
      (let ([loose (read-relation reader schema "loose")] [parted (read-relation reader schema "parted")])
        (check-equal? '(#f #f) (map relation-key (list loose parted)))
        (check-order writer reader loose '() "select v from loose order by ctid" '(1))
        (check-order writer reader loose '(("n" . #f)) "select v from loose order by n desc nulls last, ctid desc" '(1))
        (check-order writer reader parted '() "select v from parted order by tableoid, ctid" '(1))))))

(test "a view is read again from its start with a larger count, and has a last row only in an order"
  (on-both
    (lambda (name schema writer reader)
      (execute! writer "create table seen (id int primary key, n int)" (insert-values "seen" (map (lambda (i) (list i (and (> (mod i 4) 0) (mod i 7)))) (iota 40)))
        "create view twice as select id, n from seen union all select id, n from seen")
      (let* ([view (read-relation reader schema "twice")] [plain (make-selection view)] [ordered (make-selection view '(("n" . #f) ("id" . #t)) '())]
             [whole (first-values (link-query writer "select id from twice order by n desc nulls last, id"))])
        (check-equal? 'view (relation-kind view))
        (check (not (selection-continues? plain)))
        (check (not (selection-has-end? plain)))
        (let ([p (read-first reader plain 30)])
          (check-equal? '(30 #t #f) (list (page-count p) (page-more-after? p) (page-last p))))
        (check-equal? 80 (page-count (read-first reader plain 100)))
        (check-raises assertion-violation? (read-last reader plain 10))
        (check-equal? (list-head whole 50) (ids (read-first reader ordered 50) '(0)))
        (check-equal? (list-tail whole 30) (ids (read-last reader ordered 50) '(0)))
        (check-raises assertion-violation? (read-after reader ordered '(1 2) 10))))))

(test "an order by long values continues by the whole value though the page has it cut"
  (on-both
    (lambda (name schema writer reader)
      (define (long i) (string-append (make-string 1500 #\x) (string (integer->char (+ 97 (mod (* i 7) 26))))))
      (execute! writer "create table long (id int primary key, t text)"
        (insert-values "long" (map (lambda (i) (list i (and (> (mod i 6) 0) (format "'~a'" (long i))))) (iota 45))))
      (let ([relation (read-relation reader schema "long")])
        (check-order writer reader relation '(("t" . #t)) "select id from long order by t nulls last, id" '(0))
        (check-order writer reader relation '(("t" . #f)) "select id from long order by t desc nulls last, id desc" '(0))
        (check-equal? 1501 (page-cut (read-first reader (make-selection relation '(("t" . #t)) '()) 3) 0 1))))))

(test "rows added, removed and changed between two pages leave the others read once each"
  (on-both
    (lambda (name schema writer reader)
      (execute! writer "create table moving (id int primary key, n int)" (insert-values "moving" (map (lambda (i) (list (* 10 i) i)) (iota 40))))
      (let* ([s (make-selection (read-relation reader schema "moving") '(("n" . #t)) '())] [first (read-first reader s 10)])
        (execute! writer "delete from moving where id in (90, 0, 150)" "insert into moving values (91, 9), (5, -1)")
        (let ([next (read-after reader s (page-last first) 10)])
          (check-equal? '("91" "100" "110" "120" "130" "140" "160" "170" "180" "190") (ids next '(0)))
          (check-equal? '("5" "10" "20" "30" "40" "50" "60" "70" "80") (ids (read-before reader s (page-first next) 100) '(0))))))))

(test "a page is one statement, and leaves no transaction, cursor or lock behind"
  (postgres
    (lambda (schema writer reader)
      (let ([s (make-selection (read-relation reader schema "t") '(("a" . #t) ("b" . #f)) '())] [pid (link-query reader "select pg_backend_pid()")])
        (read-after reader s (page-last (read-first reader s 10)) 10)
        (check-equal? 'idle (link-transaction reader))
        (check-equal? (list (vector "idle" #f "0"))
          (link-query writer "select state, xact_start, (select count(*) from pg_locks where pid = a.pid) from pg_stat_activity a where pid = "
            (vector-ref (car pid) 0)))
        (check-equal? '() (link-query reader "select name from pg_cursors where name <> ''")))))
  (sqlite
    (lambda (schema writer reader)
      (read-first reader (make-selection (read-relation reader schema "t")) 10)
      ;; A statement left half read would keep this from being written.
      (execute! writer "begin exclusive" "insert into t values (1, 1, 100000)" "commit")
      (check-equal? 'idle (link-transaction reader)))))

(test "a referenced row is found by its key, and the count and the estimate say which they are"
  (on-both
    (lambda (name schema writer reader)
      (let* ([relation (read-relation reader schema "t")] [s (make-selection relation '(("a" . #t)) '())] [key (if (eq? name 'postgres) '("77") '(77))]
             [p (read-row reader s key)])
        (check-equal? '("77") (ids p '(2)))
        (check-equal? key (page-key p 0))
        (check-equal? 0 (page-count (read-row reader s (if (eq? name 'postgres) '("-1") '(-1)))))
        (let ([after (read-after reader s (page-last p) 3)] [before (read-before reader s (page-first p) 3)]
              [whole (first-values (link-query writer "select id from t order by a nulls last, id"))])
          (let ([tail (cdr (member "77" whole))])
            (check-equal? (list-head tail (min 3 (length tail))) (ids after '(2))))
          (let ([head (cdr (member "77" (reverse whole)))])
            (check-equal? (reverse (list-head head (min 3 (length head)))) (ids before '(2)))))
        (check-equal? (if (eq? name 'postgres) 150 151) (count-rows reader s))
        (check-equal? #f (estimate-rows reader s))
        (execute! writer "analyze")
        (check-equal? (if (eq? name 'postgres) 150 151) (estimate-rows reader s))
        (check-equal? 1 (count-rows reader (selection-with-terms s (list (make-term 'equal "id" (car key))))))))))

(test "a column of composite values keeps its order with fields that are NULL"
  (postgres
    (lambda (schema writer reader)
      (execute! writer "create type duo as (x int, y int)" "create table duos (id int primary key, d duo)"
        "insert into duos values (1, (1, 1)), (2, (1, null)), (3, null), (4, (null, null)), (5, (null, 2)), (6, (0, 5)), (7, (1, null)), (8, null)")
      (let ([relation (read-relation reader schema "duos")])
        (for-each
          (lambda (up?)
            (let ([d (if up? "asc" "desc")])
              (check-order writer reader relation (list (cons "d" up?)) (format "select id from duos order by d ~a nulls last, id ~a" d d) '(0))))
          '(#t #f))
        (check-equal? '(2 6)
          (map (lambda (operator) (count-rows reader (make-selection relation '() (list (make-term operator "d" #f))))) '(null not-null)))))))

(test "a table may have a name the page's statement uses"
  (on-both
    (lambda (name schema writer reader)
      (for-each
        (lambda (table)
          (execute! writer (format "create table ~a (id integer primary key, v text)" table) (format "insert into ~a values (1, 'a'), (2, null), (3, 'b')" table))
          (check-equal? '("1" "3" "2") (walk-forwards reader (make-selection (read-relation reader schema table) '(("v" . #t)) '()) 1 '(0))))
        '("tuna_page" "tuna_page_rows" "tuna_rows" "tuna_run_0" "q")))))

(test "a table of many columns is read, cut values and all"
  (on-both
    (lambda (name schema writer reader)
      (define columns (map (lambda (i) (format "c~a" i)) (iota 300)))
      (execute! writer (list "create table wide (id int primary key" (apply string-append (map (lambda (c) (format ", ~a text" c)) columns)) ")")
        (list "insert into wide values (1" (apply string-append (map (lambda (i) (format ", '~a'" (make-string (if (memv i '(0 149 299)) 1200 3) #\x))) (iota 300))) ")"))
      (let ([p (read-first reader (make-selection (read-relation reader schema "wide") '(("c5" . #t)) '()) 10)])
        (check-equal? '(1 150 300) (filter (lambda (i) (page-cut p 0 i)) (iota 301)))
        (check-equal? '(1200 1200 1200) (map (lambda (i) (page-cut p 0 i)) '(1 150 300)))))))

(test "whatever happens to other rows between the pages, a row nobody touches is read once and in its place"
  (on-both
    (lambda (name schema writer reader)
      (do ([round 0 (+ round 1)]) ((= round 12))
        (let ([table (format "stormy_~a" round)])
          (execute! writer (format "create table ~a (id integer primary key, a int, b int)" table)
            (insert-values table (map (lambda (i) (list i (and (> (random 4) 0) (random 6)) (and (> (random 4) 0) (random 4)))) (iota 90))))
          ;; Ids that three divides stay as they are.
          (let* ([order (list (cons "a" (= 0 (random 2))) (cons "b" (= 0 (random 2))))] [s (make-selection (read-relation reader schema table) order '())]
                 [touch! (lambda ()
                           (let ([id (let pick () (let ([i (random 120)]) (if (= 0 (mod i 3)) (pick) i)))])
                             (case (random 3)
                               [(0) (execute! writer (format "delete from ~a where id = ~a" table id))]
                               [(1) (execute! writer (format "update ~a set a = ~a, b = ~a where id = ~a" table (random 7) (random 5) id))]
                               [else (execute! writer (format "insert into ~a values (~a, ~a, null) on conflict do nothing" table id (random 7)))])))]
                 [direction (lambda (up?) (if up? "asc" "desc"))]
                 [still (lambda (ids) (filter (lambda (id) (= 0 (mod (string->number id) 3))) ids))]
                 [expected (first-values
                             (link-query writer
                               (format "select id from ~a where id % 3 = 0 order by a ~a nulls last, b ~a nulls last, id ~a" table (direction (cdar order)) (direction (cdadr order)) (direction (cdadr order)))))])
            (define (walk p next more?) (let loop ([p p] [found (list p)]) (touch!) (touch!) (if (more? p) (let ([p (next p)]) (loop p (cons p found))) found)))
            (define (ids-of pages) (apply append (map (lambda (p) (ids p '(0))) pages)))
            (check-equal? expected (still (ids-of (reverse (walk (read-first reader s 8) (lambda (p) (read-after reader s (page-last p) 8)) page-more-after?)))))
            (check-equal? expected (still (ids-of (walk (read-last reader s 8) (lambda (p) (read-before reader s (page-first p) 8)) page-more-before?))))))))))
