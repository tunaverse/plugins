#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database rows) (database pages) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database guarded")

(define owner (database-test/server:open-postgres "guarded" 'sql))

(define (execute! link . statements) (for-each (lambda (s) (link-run link s)) statements))

(define (outcome-of link sql)
  (guard (c [(failure? c) (failure-kind c)])
    (link-run-read-only link sql (lambda (rows) #t))
    'ran))

(execute! owner "create table t (id int)" "create sequence sq" "insert into t values (1)"
  "create procedure pc() language plpgsql as 'begin insert into t values (50); commit; end'" "create function f() returns void language sql as 'delete from t'")

(define (postgres-state)
  (link-query owner "select (select array_agg(id) from t), (select last_value from sq), (select count(*) from pg_prepared_xacts), (select count(*) from pg_class where relname in ('made', 'tt'))"))

(test "nothing typed on a read-only connection to PostgreSQL changes a table or a sequence, by its superuser"
  (let ([link (database-test/server:open-postgres "guarded" 'sql #t)] [before (postgres-state)])
    (for-each
      (lambda (sql) (outcome-of link sql) (check-equal? (cons sql before) (cons sql (postgres-state))) (check-equal? 'idle (link-transaction link)))
      '("insert into t values (2)" "commit" "rollback" "commit and chain" "begin read write" "set default_transaction_read_only = off"
        "set session characteristics as transaction read write" "set transaction read write"
        "select set_config('default_transaction_read_only', 'off', false)"
        "do $$begin set transaction read write; insert into t values (3); end$$" "do $$begin set transaction read write; perform nextval('sq'); end$$"
        "do $$begin set transaction read write; insert into t values (4); commit; end$$" "do $$begin commit; insert into t values (5); end$$"
        "do $$begin commit; set default_transaction_read_only = off; commit; insert into t values (5); end$$"
        "call pc()" "prepare transaction 'x'" "insert into t values (6); commit" "commit; insert into t values (7)"
        "delete from t where true" "with x as (delete from t returning *) select * from x" "select f()" "truncate t" "drop table t"
        "create table made (x int)" "vacuum t" "explain analyze delete from t" "select 1" "copy t from stdin"))
    (check-equal? 'read-only (outcome-of link "insert into t values (2)"))
    (check-equal? '(#("on")) (link-query link "show default_transaction_read_only"))
    ;; Without the wrapper the setting alone still refuses it.
    (check-equal? 'read-only (guard (c [(failure? c) (failure-kind c)]) (link-run link "insert into t values (2)")))))

(test "a read-only statement gives its rows, and stops at as many as are wanted"
  (let ([link (database-test/server:open-postgres "guarded" 'sql #t)] [found 0])
    (let ([o (link-run-read-only link "select g from generate_series(1, 100000000) g"
               (lambda (rows) (set! found (+ found (rows-count rows))) (< found 1000)))])
      (check-equal? '(#t 1000) (list (outcome-stopped? o) found)))
    (check-equal? 'idle (link-transaction link))
    (check-equal? '(#("1")) (link-query link "select 1"))))

(test "a statement that writes and gives rows is read to its end, whatever is kept of them"
  (let ([kept 0])
    (execute! owner "create table many (id int)" "create function add_one(i int) returns int language sql as 'insert into many values (i) returning id'")
    (link-run owner "select add_one(g) from generate_series(1, 1000) g" (lambda (rows) (set! kept (min 300 (+ kept (rows-count rows)))) #t))
    (check-equal? '(300 (#("1000"))) (list kept (link-query owner "select count(*) from many")))
    ;; Stopped, this one is as if it never ran, which is why it is not.
    (link-run owner "select add_one(g) from generate_series(1, 100000) g" (lambda (rows) #f))
    (check-equal? '(#("1000")) (link-query owner "select count(*) from many"))))

;; map may take its list in any order.
(define (in-order proc items)
  (let loop ([items items] [found '()]) (if (null? items) (reverse found) (loop (cdr items) (cons (proc (car items)) found)))))

(define file (string-append (getenv "HOME") "/writes.db"))
(database-test/server:make-sqlite! file)
(define lite (database-test/server:open-sqlite file 'sql))
(define (on-both proc) (proc owner) (proc lite))
(define (number v) (if (string? v) (string->number v) v))
(define (count link table) (number (vector-ref (car (link-query link (string-append "select count(*) from " table))) 0)))

(test "stopping a statement that writes does not take back what it wrote"
  (on-both
    (lambda (link)
      (execute! link "create table kept (id integer)")
      (check (outcome-stopped?
               (link-run link "insert into kept with recursive n(i) as (select 1 union all select i + 1 from n where i < 1000) select i from n returning id" (lambda (rows) #f))))
      (check-equal? 1000 (count link "kept")))))

(test "a stopped query fails PostgreSQL's open transaction, and not one that runs read-only"
  (execute! owner "begin" "insert into kept values (0)")
  (link-run-read-only owner "select generate_series(1, 10000000)" (lambda (rows) #f))
  (check-equal? 'open (link-transaction owner))
  (check-equal? 1001 (count owner "kept"))
  (link-run owner "select generate_series(1, 10000000)" (lambda (rows) #f))
  (check-equal? 'failed (link-transaction owner))
  (execute! owner "rollback"))

(test "a statement is counted by the rows it names, not by those a trigger or a cascade changed"
  (execute! owner "create table log (n int)" "create function note() returns trigger language plpgsql as 'begin insert into log values (1); return new; end'")
  (execute! lite "create table log (n int)")
  (on-both
    (lambda (link)
      (define (counted sql) (outcome-count (link-run link sql)))
      (execute! link "create table up (id integer primary key, n int)" "create table down (id integer primary key, up integer references up on delete cascade)"
        (if (eq? link owner) "create trigger noted after update on up for each row execute function note()" "create trigger noted after update on up begin insert into log values (1); end"))
      (check-equal? '(2 3 1 0 1 0 #f #f #f)
        (in-order counted
          '("insert into up values (1, 0), (2, 0)" "insert into down values (1, 1), (2, 1), (3, 1)" "update up set n = 1 where id = 2" "update up set n = 1 where id = 9"
            "delete from up where id = 1" "/* none */ delete from up where id = 9 returning id" "select * from up" "create table further (x int)" "begin")))
      (check-equal? '(0 1) (list (count link "down") (count link "log")))
      (execute! link "rollback"))))

(test "a statement is found to write without writing, inside a transaction of the user's as well"
  (on-both
    (lambda (link)
      (define (kind sql) (guard (c [(failure? c) (failure-kind c)]) (link-run-read-only link sql (lambda (rows) #t)) 'ran))
      (define (check-kinds)
        (check-equal? '(ran read-only read-only read-only read-only read-only ran read-only)
          (in-order kind '("select * from kept" "insert into kept values (7)" "delete from kept where true" "with x as (select 1) insert into kept select 1" "drop table kept"
                      "create table made_up (x int)" "explain select * from kept" "update kept set id = 0 returning id"))))
      (check-kinds)
      (check-equal? 1000 (count link "kept"))
      (execute! link "begin" "insert into kept values (-1)")
      (check-kinds)
      (check-equal? 'other (kind "select nonsense from"))
      (check-equal? '(open 1001) (list (link-transaction link) (count link "kept")))
      ;; What it says of the transaction itself it does.
      (check-equal? 'ran (kind "savepoint a"))
      (execute! link "insert into kept values (-2)")
      (check-equal? 'ran (kind "rollback to savepoint a"))
      (check-equal? 1001 (count link "kept"))
      (execute! link "commit")
      (check-equal? '(idle 1001) (list (link-transaction link) (count link "kept"))))))

(test "an outcome says when what a statement did to the session was taken back with it"
  (define (undone? sql) (outcome-undone? (link-run-read-only owner sql (lambda (rows) #t))))
  (check-equal? '(#f #f #f #t #t) (in-order undone? '("select 1" "show work_mem" "explain select 1" "set work_mem = '77MB'" "begin")))
  (execute! owner "begin")
  (check-equal? '(#f #t #f) (in-order undone? '("select 1" "set work_mem = '77MB'" "commit")))
  (check-equal? 'idle (link-transaction owner)))

(test "SQLite's pragmas that set or do something are found, and full-text search only reads"
  (define (kind sql) (guard (c [(failure? c) (failure-kind c)]) (link-run-read-only lite sql (lambda (rows) #t)) 'ran))
  (execute! lite "create virtual table words using fts5(t)" "insert into words values ('some words')")
  (let ([lite* lite])
    (set! lite (database-test/server:open-sqlite file 'sql))
    (check-equal? '(ran ran ran read-only read-only read-only read-only)
      (in-order kind (list "select * from words where words match 'some'" "pragma user_version" "pragma table_info(kept)" "pragma user_version = 7" "pragma wal_checkpoint"
                  "explain pragma user_version = 8" (string-append "attach '" file "2' as x"))))
    (check-equal? '(#(0)) (link-query lite* "pragma user_version"))
    (check (not (file-exists? (string-append file "2"))))
    ;; The refusal is gone with the statement.
    (execute! lite "insert into words values ('more')")))

(define (home name) (string-append (getenv "HOME") "/" name))

(define (contents path) (call-with-port (open-file-input-port path) get-bytevector-all))

(test "nothing typed on a read-only connection to a file changes it, or makes or changes another"
  (database-test/server:make-sqlite! (home "a.db") "create table t (x)" "insert into t values (1)")
  (database-test/server:make-sqlite! (home "b.db") "create table t (x)")
  (let ([link (database-test/server:open-sqlite (home "a.db") 'sql #t)] [before (list (contents (home "a.db")) (contents (home "b.db")))])
    (for-each
      (lambda (sql)
        (check (pair? (list sql (outcome-of link sql))))
        (check-equal? before (list (contents (home "a.db")) (contents (home "b.db"))))
        (check-equal? '(#f #f) (map file-exists? (list (home "c.db") (home "d.db")))))
      (list "insert into t values (2)" "delete from t" "drop table t" "pragma query_only = off" "insert into t values (3)" "pragma journal_mode = wal"
        (string-append "attach '" (home "b.db") "' as b") "insert into b.t values (1)" (string-append "attach '" (home "c.db") "' as c") "create table c.t (x)"
        (string-append "attach 'file:" (home "b.db") "?mode=rwc' as b") (string-append "vacuum into '" (home "d.db") "'") "vacuum" "create temp table tt (x)" "pragma user_version = 7"))
    (check-equal? 'read-only (outcome-of link "insert into t values (2)"))
    (check-equal? 'denied (outcome-of link (string-append "attach '" (home "b.db") "' as b")))))

(test "browsing a file that may be written lets the save write, and browsing PostgreSQL does not write by itself"
  (let ([link (database-test/server:open-sqlite (home "a.db") 'rows)])
    (link-run link "insert into t values (2)")
    (check-equal? '(#(2)) (link-query link "select count(*) from t")))
  (let ([link (database-test/server:open-postgres "guarded" 'rows)])
    (check-equal? 'read-only (guard (c [(failure? c) (failure-kind c)]) (link-run link "insert into t values (2)")))
    (execute! link "begin read write" "insert into t values (2)" "rollback")))

(define (refusal path) (guard (c [(failure? c) (failure-message c)]) (link-close! (database-test/server:open-sqlite path 'rows)) 'opened))

(test "opening a file never makes one, and one that is no database says so"
  (check-equal? (string-append "there is no file " (home "typo.db")) (refusal (home "typo.db")))
  (check (not (file-exists? (home "typo.db"))))
  (check-equal? (string-append (getenv "HOME") " is a folder") (refusal (getenv "HOME")))
  (call-with-output-file (home "text.db") (lambda (p) (put-string p (make-string 3000 #\a))))
  (check-equal? "file is not a database" (refusal (home "text.db")))
  (check-equal? 3000 (bytevector-length (contents (home "text.db")))))

(test "a file from someone else runs nothing of its schema's that is not harmless, and foreign keys hold"
  (database-test/server:make-sqlite! (home "foreign.db") "create table t (x)" "create view v as select tuna_fingerprint(x'00') as x"
    "create table a (id integer primary key)" "create table b (a integer references a)")
  (let ([link (database-test/server:open-sqlite (home "foreign.db") 'rows)])
    (check-equal? '(#(0)) (link-query link "pragma trusted_schema"))
    (check-equal? "unsafe use of tuna_fingerprint()" (guard (c [(failure? c) (failure-message c)]) (link-query link "select * from v")))
    (check (failure? (guard (c [(failure? c) c]) (link-run link "insert into b values (1)"))))))

(test "what a session is set to outlasts what is typed to reset it"
  (let ([sql (database-test/server:open-postgres "guarded" 'sql #t)])
    (for-each
      (lambda (reset)
        (link-run sql reset)
        (check-equal? '(#("on" "1" "hex")) (link-query sql "select current_setting('default_transaction_read_only'), current_setting('extra_float_digits'), current_setting('bytea_output')")))
      '("reset all" "discard all"))
    (check-equal? '(#("0")) (link-query sql "select count(*) from pg_settings where source = 'session'"))))

(test "PostgreSQL's dates come as ISO, in the order the server has"
  (link-run owner "alter database guarded set datestyle = 'German'")
  (let ([link (database-test/server:open-postgres "guarded" 'rows)])
    (check-equal? '(#("2026-03-04")) (link-query link "select date '2026-03-04'"))
    ;; The order in which a typed date is read stays the server's.
    (check-equal? '(#("ISO, DMY")) (link-query link "show datestyle"))))
