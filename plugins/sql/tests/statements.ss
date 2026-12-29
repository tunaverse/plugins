#!tuna
(import (tuna) (test) (sql statements))

(define (split dialect text)
  (map (lambda (s)
         (let ([part (substring text (statement-code-start s) (statement-end s))])
           (if (eq? (statement-kind s) 'sql) part (list (statement-kind s) part))))
       (split-statements text dialect)))

(define (check-split dialects text expected)
  (for-each (lambda (d) (check-equal? expected (split d text))) dialects))

(define both '(postgres sqlite))

(test "a ; ends a statement, except inside a string, a quoted name or a comment; empty statements are none"
  (check-split both "SELECT 1; SELECT 2;" '("SELECT 1;" "SELECT 2;"))
  (check-split both "SELECT 1;\nSELECT 2" '("SELECT 1;" "SELECT 2"))
  (check-split both ";;\nSELECT 1;;\n" '("SELECT 1;"))
  (check-split both "SELECT 'a;b''c;'; SELECT 2" '("SELECT 'a;b''c;';" "SELECT 2"))
  (check-split both "SELECT \"a;\"\"b\" FROM t; SELECT 2" '("SELECT \"a;\"\"b\" FROM t;" "SELECT 2"))
  (check-split both "SELECT 1 -- no; stop\n , 2 /* ; */; SELECT 3" '("SELECT 1 -- no; stop\n , 2 /* ; */;" "SELECT 3"))
  (check-split both "-- nothing; here\n/* ; */\n" '()))

(test "a blank line never splits, and an unterminated string takes the rest of the text"
  (check-split both "DELETE FROM a\n\nWHERE id = 1;" '("DELETE FROM a\n\nWHERE id = 1;"))
  (check-split both "SELECT 'a;\nDELETE FROM t;" '("SELECT 'a;\nDELETE FROM t;")))

(test "PostgreSQL nests block comments, reads E'' and dollar quotes, and takes $1 and a$b for no quote"
  (check-split '(postgres) "SELECT /* a /* b; */ c; */ 1; SELECT 2" '("SELECT /* a /* b; */ c; */ 1;" "SELECT 2"))
  (check-split '(sqlite) "SELECT /* a /* b */ 1; SELECT 2 /* */" '("SELECT /* a /* b */ 1;" "SELECT 2 /* */"))
  (check-split '(postgres) "SELECT E'it\\'s;'; SELECT 2" '("SELECT E'it\\'s;';" "SELECT 2"))
  (check-split '(postgres) "SELECT E'a'\n'b\\';c'; SELECT 2" '("SELECT E'a'\n'b\\';c';" "SELECT 2"))
  (check-split '(postgres) "SELECT 'C:\\'; SELECT 2" '("SELECT 'C:\\';" "SELECT 2"))
  (check-split '(postgres) "DO $$ BEGIN PERFORM 1; END $$; SELECT 2" '("DO $$ BEGIN PERFORM 1; END $$;" "SELECT 2"))
  (check-split '(postgres) "CREATE FUNCTION f() RETURNS text AS $f$ SELECT $$;$$; $f$ LANGUAGE sql; SELECT 2"
    '("CREATE FUNCTION f() RETURNS text AS $f$ SELECT $$;$$; $f$ LANGUAGE sql;" "SELECT 2"))
  (check-split '(postgres) "SELECT a$b$ FROM t; SELECT $1, $2; SELECT 2" '("SELECT a$b$ FROM t;" "SELECT $1, $2;" "SELECT 2"))
  (check-split '(postgres) "DO $x$ BEGIN;\nDROP TABLE t;" '("DO $x$ BEGIN;\nDROP TABLE t;"))
  (check-split '(postgres) "SELECT 1 +-- ;\n 2; SELECT 3" '("SELECT 1 +-- ;\n 2;" "SELECT 3")))

(test "PostgreSQL keeps a rule's list of statements and a BEGIN ATOMIC body whole"
  (check-split '(postgres) "CREATE RULE r AS ON INSERT TO t DO (NOTIFY a; NOTIFY b); SELECT 2"
    '("CREATE RULE r AS ON INSERT TO t DO (NOTIFY a; NOTIFY b);" "SELECT 2"))
  (check-split '(postgres)
    "CREATE OR REPLACE FUNCTION f(x int) RETURNS int LANGUAGE sql BEGIN ATOMIC SELECT CASE WHEN x > 0 THEN 1 END; SELECT 2; END; SELECT 3"
    '("CREATE OR REPLACE FUNCTION f(x int) RETURNS int LANGUAGE sql BEGIN ATOMIC SELECT CASE WHEN x > 0 THEN 1 END; SELECT 2; END;"
      "SELECT 3"))
  (check-split '(postgres) "BEGIN; UPDATE t SET a = 1; END;" '("BEGIN;" "UPDATE t SET a = 1;" "END;")))

(test "a SQLite trigger ends at ; END ;, and BEGIN is a statement of its own"
  (check-split '(sqlite)
    "CREATE TRIGGER g AFTER UPDATE ON t BEGIN\n  INSERT INTO log VALUES (CASE WHEN 1 THEN 2 END);\n  DELETE FROM x;\nEND;\nSELECT 2;"
    '("CREATE TRIGGER g AFTER UPDATE ON t BEGIN\n  INSERT INTO log VALUES (CASE WHEN 1 THEN 2 END);\n  DELETE FROM x;\nEND;"
      "SELECT 2;"))
  (check-split '(sqlite) "create temp trigger g after insert on t begin update x set \"end\" = end; end ; select 1"
    '("create temp trigger g after insert on t begin update x set \"end\" = end; end ;" "select 1"))
  (check-split '(sqlite) "BEGIN; DELETE FROM t; COMMIT;" '("BEGIN;" "DELETE FROM t;" "COMMIT;"))
  (check-split '(sqlite) "SELECT [a;b], `c;d` FROM t; SELECT 2" '("SELECT [a;b], `c;d` FROM t;" "SELECT 2")))

(test "psql's commands and COPY data are statements a run cannot send"
  (check-split '(sqlite) ".mode box\nSELECT 1;\n.tables\nSELECT 2;"
    '((shell-command ".mode box") "SELECT 1;" (shell-command ".tables") "SELECT 2;"))
  (check-split '(sqlite) "SELECT t\n.a FROM t; SELECT 2" '("SELECT t\n.a FROM t;" "SELECT 2"))
  (check-split '(postgres) "\\set x 1\n\\c shop\nSELECT :x;\n\\d t\n"
    '((psql-command "\\set x 1") (psql-command "\\c shop") "SELECT :x;" (psql-command "\\d t")))
  (check-split '(postgres) "SELECT 1 \\g\nSELECT 2 \\gset\n" '("SELECT 1 \\g" "SELECT 2 \\gset"))
  (check-split '(postgres) "CREATE RULE x AS ON INSERT TO t DO NOTIFY a \\; NOTIFY b; SELECT 2"
    '("CREATE RULE x AS ON INSERT TO t DO NOTIFY a \\; NOTIFY b;" "SELECT 2"))
  (check-split '(postgres) "COPY public.t (a) FROM stdin;\nx;'\n$$\n\\.\nSELECT 2;"
    '((copy "COPY public.t (a) FROM stdin;") (copy-data "x;'\n$$\n\\.") "SELECT 2;"))
  (check-split '(postgres) "COPY (SELECT 1 FROM stdin) TO STDOUT; SELECT 2" '("COPY (SELECT 1 FROM stdin) TO STDOUT;" "SELECT 2"))
  (check-split '(postgres) "COPY t FROM STDIN;\r\n1\r\n\\.\r\nSELECT 2;"
    '((copy "COPY t FROM STDIN;") (copy-data "1\r\n\\.\r") "SELECT 2;")))

(test "a backquoted name written against an operator is read whole"
  (check-split '(sqlite) "SELECT * FROM t WHERE x=`a;b`; SELECT 2" '("SELECT * FROM t WHERE x=`a;b`;" "SELECT 2")))

(define (refusal dialect text)
  (unrunnable text (split-statements text dialect)))

(test "unrunnable names why the first statement cannot be run and its line"
  (check-equal? #f (refusal 'postgres "SELECT 1;\nSELECT '\\c';"))
  (check-equal? '(psql-command . 3) (refusal 'postgres "SELECT 1;\n\n\\c other\nSELECT 2;"))
  (check-equal? '(psql-command . 2) (refusal 'postgres "SELECT 1\n\\gexec\n"))
  (check-equal? '(shell-command . 2) (refusal 'sqlite "SELECT 1;\n.mode box\n"))
  (check-equal? '(copy-from-stdin . 1) (refusal 'postgres "COPY t FROM STDIN;"))
  (check-equal? '(psql-command . 1) (refusal 'postgres "SELECT 1 \\; SELECT 2;"))
  (check-equal? '(psql-command . 2) (refusal 'postgres "SELECT 1;\nSELECT \\:x;")))

(define (at marked)
  (let* ([i (let find ([i 0]) (if (char=? (string-ref marked i) #\⌁) i (find (+ i 1))))]
         [text (string-append (substring marked 0 i) (substring marked (+ i 1) (string-length marked)))]
         [s (statement-at text (split-statements text 'postgres) i)])
    (and s (substring text (statement-code-start s) (statement-end s)))))

(test "the statement at point holds point, or ended on point's line, or has no blank line between, the one before first"
  (check-equal? "SELECT 2;" (at "SELECT 1;\nSEL⌁ECT 2;\nSELECT 3;"))
  (check-equal? "SELECT 1;" (at "SELECT 1;⌁\nSELECT 2;"))
  (check-equal? "SELECT 1;" (at "SELECT 1; -- one ⌁\nSELECT 2;"))
  (check-equal? "SELECT 2;" (at "SELECT 1;\nSELECT 2;\n⌁"))
  (check-equal? "SELECT 2;" (at "SELECT 1;\n\n-- the ⌁second\nSELECT 2;"))
  (check-equal? "SELECT 2;" (at "SELECT 1;\n-- about ⌁two\nSELECT 2;"))
  (check-equal? "SELECT 2;" (at "SELECT 1;\n\n⌁\nSELECT 2;"))
  (check-equal? #f (at "SELECT 1;\n\n⌁\n\nSELECT 2;"))
  (check-equal? #f (at "SELECT 1;\n\n\n⌁"))
  (check-equal? "DELETE FROM a\n\nWHERE id = 1;" (at "DELETE FROM a\n⌁\nWHERE id = 1;"))
  (check-equal? "SELECT 1;" (at "SELECT ⌁1; SELECT 2;"))
  (check-equal? "SELECT 2;" (at "SELECT 1; ⌁SELECT 2;"))
  (check-equal? "CREATE FUNCTION f() RETURNS int AS $$\n  SELECT 1;\n$$ LANGUAGE sql;"
    (at "CREATE FUNCTION f() RETURNS int AS $$\n  SELECT ⌁1;\n$$ LANGUAGE sql;\nSELECT 2;"))
  (check-equal? #f (at "⌁")))

(define (created dialect text)
  (map (lambda (s)
         (let-values ([(kind name position) (created-object text s dialect)])
           (and kind (list kind name (substring text position (+ position 3))))))
       (split-statements text dialect)))

(test "created-object gives the kind and the name of what a CREATE statement makes"
  (check-equal? '((table "public.orders" "pub") (view "v" "v A") (view "m" "m A") (index "i_name" "i_n")
                  (index "on t" "t (") (function "f" "f()") (procedure "p" "p()") (trigger "g" "g B")
                  (type "mood" "moo") (table "\"Change Log\"" "\"Ch") (schema "audit" "aud") #f #f)
    (created 'postgres
      (string-append
        "CREATE TABLE IF NOT EXISTS public.orders (id int);\n"
        "create or replace view v AS SELECT 1;\n"
        "CREATE MATERIALIZED VIEW m AS SELECT 1;\n"
        "CREATE UNIQUE INDEX CONCURRENTLY i_name ON t (a);\n"
        "CREATE INDEX ON t (a);\n"
        "CREATE FUNCTION f() RETURNS int AS $$ CREATE TABLE no() $$;\n"
        "CREATE PROCEDURE p() AS $$ $$;\n"
        "CREATE TRIGGER g BEFORE INSERT ON t EXECUTE FUNCTION f();\n"
        "-- a comment\nCREATE TYPE mood AS ENUM ('a');\n"
        "CREATE TEMP TABLE \"Change Log\" (x int);\n"
        "CREATE SCHEMA audit;\n"
        "CREATE USER MAPPING FOR u SERVER s;\n"
        "SELECT 'CREATE TABLE no';")))
  (check-equal? '((table "docs" "doc") (table "main.t" "mai") (trigger "g" "g A"))
    (created 'sqlite
      (string-append
        "CREATE VIRTUAL TABLE docs USING fts5(body);\n"
        "CREATE TABLE main.t (a);\n"
        "CREATE TRIGGER g AFTER INSERT ON t BEGIN SELECT 1; END;"))))

(define (summary dialect text) (statement-summary text (car (split-statements text dialect)) dialect))

(test "a statement is named by its verb and what it is about"
  (define (check-summaries dialect . pairs)
    (let loop ([pairs pairs]) (unless (null? pairs) (check-equal? (cadr pairs) (summary dialect (car pairs))) (loop (cddr pairs)))))
  (check-summaries 'postgres
    "-- late\nselect o.id, extract(day from o.at) from orders o join customers c on true;" "select orders"
    "SELECT 1" "select" "select * from (select 1) x" "select" "table orders" "select orders" "values (1)" "select"
    "with x as (delete from t returning *) insert into only log select * from x" "insert log"
    "with a as (select 1) select * from public.\"Odd one\" where true" "select public.\"Odd one\""
    "update only orders set a = 1" "update orders" "delete from orders using x" "delete orders" "merge into t using s on true when matched then delete" "merge t"
    "vacuum (verbose, analyze) orders" "vacuum orders" "vacuum" "vacuum" "call rebuild_totals()" "call rebuild_totals"
    "create or replace function f() returns int language sql as 'select 1'" "create function f" "create unique index concurrently if not exists by_day on t (a)" "create index by_day"
    "create temp table if not exists x (a int)" "create table x" "create materialized view m as select 1" "create view m" "drop table if exists a, b" "drop table a"
    "alter table orders add column x int" "alter table orders" "begin" "begin" "start transaction" "start" "rollback to savepoint a" "rollback to a" "commit" "commit" "savepoint a" "savepoint a"
    "explain (analyze) select 1" "explain select" "explain analyze delete from t" "explain delete" "set work_mem = '1MB'" "set work_mem" "truncate table orders" "truncate orders"
    "do $$begin end$$" "do" "refresh materialized view m" "refresh m" "comment on table t is 'x'" "comment table t" "12 + 3" "12 + 3")
  (check-summaries 'sqlite "insert or replace into [My t] values (1)" "insert [My t]" "update or ignore t set a = 1" "update t" "pragma user_version = 7" "pragma user_version"
    "create virtual table w using fts5(t)" "create table w" "explain query plan select 1" "explain select"))

(test "a statement's verb is that of the query after WITH"
  (check-equal? '("select" "delete" "select" "begin" #f)
    (map (lambda (text) (statement-verb text (car (split-statements text 'postgres)) 'postgres))
      '("with x as (insert into t values (1) returning *) select * from x" "with recursive x as (select 1) delete from t" "values (1)" "BEGIN" "(1)"))))

(define script "-- one\nselect 1;\n\nselect 'a;b'; select 3 -- same line\n;\ncopy t from stdin;\n1;2\n\\.\n\n\\d t\nselect $$x;\ny$$;\nselect 4")

(define (facts s) (and s (list (statement-start s) (statement-code-start s) (statement-end s) (statement-kind s) (statement-terminated? s))))
(define (text-of text) (lambda (from to) (substring text from to)))

(test "the statement at a place in a long text is found as in all of it, from whatever was read before"
  (let* ([text (apply string-append (map (lambda (i) (string-append script ";\n\n")) (iota 400)))] [all (split-statements text 'postgres)] [r (make-reading 'postgres)])
    (for-each
      (lambda (point) (check-equal? (cons point (facts (statement-at text all point))) (cons point (facts (reading-statement-at r (text-of text) (string-length text) point)))))
      (append (map (lambda (i) (* 7 i)) (iota 60)) (map (lambda (i) (- (string-length text) (* 11 i))) (iota 60)) (map (lambda (i) (* 311 i)) (iota (quotient (string-length text) 311)))))))

(test "after edits it is found as if nothing had been read"
  (let loop ([text script] [r (make-reading 'postgres)] [seed 7] [n 0])
    (when (< n 600)
      (let* ([next (lambda (s) (modulo (+ (* s 1103515245) 12345) 2147483648))] [a (next seed)] [b (next a)] [c (next b)] [d (next c)]
             [size (string-length text)] [at (modulo (quotient a 64) (+ size 1))] [piece (list-ref '(";" "'" "\n\n" "select 5;" "$$" "--" "" "/*" "*/" "\\g\n") (modulo (quotient b 64) 10))]
             [end (min size (+ at (modulo (quotient c 64) 4)))] [text (string-append (substring text 0 at) piece (substring text end size))] [point (modulo (quotient d 64) (+ 1 (string-length text)))])
        (reading-forget! r at)
        (check-equal? (list text point (facts (statement-at text (split-statements text 'postgres) point))) (list text point (facts (reading-statement-at r (text-of text) (string-length text) point))))
        (loop (if (> (string-length text) 600) script text) (if (> (string-length text) 600) (make-reading 'postgres) r) d (+ n 1))))))
