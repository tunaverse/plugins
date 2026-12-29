#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database pages) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database keys")
(define file (string-append (getenv "HOME") "/keys.db"))
(database-test/server:make-sqlite! file)

(define (key-names relation) (and (relation-key relation) (map key-part-name (relation-key relation))))

(define (check-keys link schema expected)
  (for-each (lambda (e) (check-equal? (cons (car e) (cdr e)) (cons (car e) (key-names (read-relation link schema (car e)))))) expected))

(test "PostgreSQL: a key is a unique index that names one row for good, the primary key first"
  (let ([link (database-test/server:open-postgres "keys" 'sql)])
    (for-each (lambda (s) (link-run link s))
      '("create table primary_first (code text not null unique, id int primary key)"
        "create table two (b int, a int, v text, primary key (a, b))"
        "create table by_index (u int not null, v text)" "create unique index on by_index (u) include (v)"
        "create table nullable (u int unique)"
        "create table partial (u int not null, live bool)" "create unique index on partial (u) where live"
        "create table expression (u text not null)" "create unique index on expression (lower(u))"
        "create table deferred (u int not null unique deferrable initially deferred)"
        "create table bare (v text)"
        "create view seen as select * from primary_first"
        "create materialized view kept as select * from primary_first" "create unique index on kept (id)"
        "create collation loose (provider = icu, locale = 'und-u-ks-level2', deterministic = false)"
        "create table stricter (t text collate loose not null)" "create unique index on stricter (t collate \"C\")"
        "create table \"Odd \"\"table\"\"\" (\"Odd \"\"id\"\"\" int primary key)" "insert into \"Odd \"\"table\"\"\" values (1)"))
    (check-keys link "public"
      '(("primary_first" "id") ("two" "a" "b") ("by_index" "u") ("nullable" . #f) ("partial" . #f) ("expression" . #f) ("deferred" . #f)
        ("bare" . #f) ("seen" . #f) ("kept" . #f) ("stricter" . #f) ("Odd \"table\"" "Odd \"id\"")))
    (check-equal? '("1") (page-key (read-first link (make-selection (read-relation link "public" "Odd \"table\"")) 5) 0))
    (when (string>=? (cdr (assq 'version (link-about link))) "18")
      (for-each (lambda (s) (link-run link s))
        '("create table unchecked (u int)" "insert into unchecked values (null), (1)" "alter table unchecked add constraint u_there not null u not valid"
          "create unique index on unchecked (u)"))
      (check-keys link "public" '(("unchecked" . #f))))))

(define (texts p i) (map (lambda (row) (page-value p row i)) (iota (page-count p))))

(test "PostgreSQL: a table with children by inheritance shows their rows too, and says why they are not to be edited"
  (let ([link (database-test/server:open-postgres "keys" 'sql)])
    (define (read name) (read-relation link "public" name))
    (define (count name) (count-rows link (make-selection (read name))))
    (define (walk s size)
      (let loop ([p (read-first link s size)] [found '()])
        (let ([found (append found (texts p 1))]) (if (page-more-after? p) (loop (read-after link s (page-last p) size) found) found))))
    (define (walk-back s size)
      (let loop ([p (read-last link s size)] [found '()])
        (let ([found (append (texts p 1) found)]) (if (page-more-before? p) (loop (read-before link s (page-first p) size) found) found))))
    (for-each (lambda (s) (link-run link s))
      '("create table parent (id int primary key, v text)" "create table child () inherits (parent)" "create table grandchild () inherits (child)"
        "insert into parent select i, 'p' || i from generate_series(1, 20) i" "insert into child select i, 'c' || i from generate_series(1, 20) i"
        "insert into child select i, 'd' || i from generate_series(1, 20) i" "insert into grandchild values (5, 'g5'), (99, 'g99')"))
    ;; Before PostgreSQL 18 a child may hold NULL where its parent does not.
    (for-each (lambda (s) (link-run link s))
      (if (string<? (cdr (assq 'version (link-about link))) "18")
          '("alter table child alter id drop not null" "insert into child values (null, 'none')")
          '("insert into child values (100, 'none')")))
    (let* ([parent (read "parent")] [s (make-selection parent)]
           [whole (map (lambda (r) (vector-ref r 0)) (link-query link "select v from parent order by id nulls last, tableoid, ctid"))])
      (check-equal? '(#f children 63) (list (relation-key parent) (relation-read-only parent) (count "parent")))
      (check-equal? whole (walk s 7))
      (check-equal? whole (walk-back s 7))
      (check-equal? (length whole) (length (walk (make-selection parent '(("v" . #f)) '()) 5)))
      ;; One row of several with one id, and one with none, are found again.
      (let ([p (read-first link s 63)])
        (for-each (lambda (row) (check-equal? (list (page-value p row 1)) (texts (read-row link s (page-key p row)) 1))) '(12 13 14 15 16 62))))
    (check-equal? '(no-key children) (map (lambda (name) (relation-read-only (read name))) '("grandchild" "child")))
    (link-run link "alter table grandchild add primary key (id)")
    (check-equal? '(("id") #f) (let ([r (read "grandchild")]) (list (key-names r) (relation-read-only r))))
    (check-equal? #f (read-estimate link "public" "parent"))
    (for-each (lambda (name) (link-run link (string-append "analyze " name))) '("parent" "child" "grandchild"))
    (check-equal? '(63 63 63)
      (list (read-estimate link "public" "parent") (relation-estimate (read "parent"))
        (object-estimate (find (lambda (o) (string=? "parent" (object-name o))) (read-objects link "public")))))
    (check-compare > (sizes-table (read-sizes link "public" "parent")) (sizes-table (read-sizes link "public" "child")))
    ;; pg_class goes on saying that it has some for a while.
    (link-run link "drop table child cascade")
    (check-equal? '(("id") #f 20) (let ([r (read "parent")]) (list (key-names r) (relation-read-only r) (count "parent"))))))

(test "PostgreSQL: a partitioned table has its partitions' rows and is edited by its key"
  (let ([link (database-test/server:open-postgres "keys" 'sql)])
    (for-each (lambda (s) (link-run link s))
      '("create table parted (id int primary key) partition by range (id)" "create table parted_1 partition of parted for values from (0) to (10)"
        "insert into parted values (1), (2)" "analyze parted_1"))
    (let ([r (read-relation link "public" "parted")])
      (check-equal? '(2 ("id") #f 2) (list (count-rows link (make-selection r)) (key-names r) (relation-read-only r) (relation-estimate r))))))

(test "why rows cannot be edited is told apart"
  (let ([link (database-test/server:open-postgres "keys" 'sql)] [lite (database-test/server:open-sqlite file 'sql)])
    (check-equal? '(no-key view view #f) (map (lambda (name) (relation-read-only (read-relation link "public" name))) '("bare" "seen" "kept" "primary_first")))
    (link-run lite "create table plain (v)")
    (link-run lite "create view looked as select * from plain")
    (link-run lite "create virtual table words using fts5(t)")
    (check-equal? '(#f view virtual-table) (map (lambda (name) (relation-read-only (read-relation lite "main" name))) '("plain" "looked" "words")))))

(test "SQLite: the rowid stands in where no key names one row, under a name no column has"
  (let ([link (database-test/server:open-sqlite file 'sql)])
    (for-each (lambda (s) (link-run link s))
      '("create table own (id integer primary key, v)" "create table falling (id integer primary key desc, v)"
        "create table by_text (code text primary key, v)" "create table by_text_never_null (code text primary key not null, v)"
        "create table bare (v)" "create table hides (rowid text, v)" "create table hides_more (rowid text, _rowid_ text)"
        "create table hides_all (rowid, _rowid_, oid)" "create table without (b text, a text, primary key (a, b)) without rowid"
        "create table partial (u not null, live)" "create unique index partial_u on partial (u) where live"
        "create table expression (u not null)" "create unique index expression_u on expression (lower(u))"
        "create table named (u text not null)" "create unique index named_u on named (u)"
        "create view seen as select * from own" "insert into hides values ('dup', 1), ('dup', 2)"))
    (check-keys link "main"
      '(("own" "id") ("falling" "_rowid_") ("by_text" "_rowid_") ("by_text_never_null" "code") ("bare" "_rowid_") ("hides" "_rowid_") ("hides_more" "oid")
        ("hides_all" . #f) ("without" "a" "b") ("partial" "_rowid_") ("expression" "_rowid_") ("named" "u") ("seen" . #f)))
    (let ([p (read-first link (make-selection (read-relation link "main" "hides")) 10)])
      (check-equal? '((1) (2)) (list (page-key p 0) (page-key p 1))))))

(test "SQLite: a key compares by its index, which can tell apart what the column does not"
  (let ([link (database-test/server:open-sqlite file 'sql)])
    (for-each (lambda (s) (link-run link s))
      '("create table stricter (t text not null collate nocase)" "create unique index stricter_t on stricter (t collate binary)"
        "insert into stricter values ('b'), ('B'), ('a')"))
    (let* ([relation (read-relation link "main" "stricter")] [s (make-selection relation)])
      (check-equal? 1 (page-count (read-row link s '("B"))))
      (check-equal? '("B" "a" "b")
        (let loop ([p (read-first link s 1)] [found '()])
          (let ([found (append found (list (page-value p 0 0)))])
            (if (page-more-after? p) (loop (read-after link s (page-last p) 1) found) found)))))))

(test "a table that is not there is said to be missing"
  (for-each
    (lambda (link schema)
      (check-equal? 'missing (guard (c [(failure? c) (failure-kind c)]) (read-relation link schema "nowhere"))))
    (list (database-test/server:open-postgres "keys" 'rows) (database-test/server:open-sqlite file 'rows)) '("public" "main")))
