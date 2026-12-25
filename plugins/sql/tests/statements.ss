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
