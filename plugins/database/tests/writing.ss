#!tuna
(import (tuna) (test) (database driver) (database rows) (database statement) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database writes")
(define pg (database-test/server:open-postgres "writes" 'sql))
(define file (string-append (getenv "HOME") "/writes.db"))
(database-test/server:make-sqlite! file)
(define lite (database-test/server:open-sqlite file 'sql))

(define (execute! link . statements) (for-each (lambda (s) (link-run link s)) statements))
(define (on-both proc) (proc pg) (proc lite))
(define (one link sql) (let ([v (vector-ref (car (link-query link sql)) 0)]) (if (number? v) (number->string v) v)))
(define (run link sql) (guard (c [(failure? c) (failure-kind c)]) (link-run-unless-writing link sql (lambda (rows) #t)) 'ran))
(define (in-order proc items) (let loop ([items items] [found '()]) (if (null? items) (reverse found) (loop (cdr items) (cons (proc (car items)) found)))))

(on-both
  (lambda (link)
    (execute! link "create table t (id integer primary key, n int)" "insert into t values (1, 1), (2, 2), (3, 3)"
      "create table under (id integer primary key, t int references t (id) on delete cascade)" "insert into under values (1, 1), (2, 1)")))
(execute! pg "create sequence sq" "create function wipe() returns void language sql as 'delete from t'" "create schema \"Odd one\"" "create table \"Odd one\".\"a.b\"\"c\" (x int)"
  "create procedure pc() language plpgsql as 'begin insert into t values (50); commit; end'" "analyze")

(test "a statement that would write is refused with nothing done, in and out of a transaction"
  (on-both
    (lambda (link)
      (define (refuses?)
        (check-equal? '(read-only read-only read-only ran ran)
          (in-order (lambda (sql) (run link sql)) '("delete from t" "insert into t values (9, 9)" "create table made (x int)" "select * from t" "explain select * from t"))))
      (refuses?)
      (execute! link "begin" "insert into t values (4, 4)")
      (refuses?)
      (check-equal? '(open "4") (list (link-transaction link) (one link "select count(*) from t")))
      (execute! link "rollback")))
  (check-equal? '(read-only read-only read-only read-only read-only)
    (in-order (lambda (sql) (run pg sql)) '("select wipe()" "select nextval('sq')" "vacuum t" "call pc()" "do $$begin set transaction read write; insert into t values (8); end$$")))
  (execute! pg "begin")
  (check-equal? 'other (run pg "do $$begin set transaction read write; insert into t values (8); end$$"))
  (execute! pg "rollback")
  (check-equal? "3" (one pg "select count(*) from t")))

(test "what a statement that does not write does to the session stays"
  (check-equal? '(ran ran ran) (in-order (lambda (sql) (run pg sql)) '("set work_mem = '7MB'" "select set_config('search_path', 'pg_temp', false)" "listen something")))
  (check-equal? '("7MB" "pg_temp" "something") (map (lambda (sql) (one pg sql)) '("show work_mem" "show search_path" "select * from pg_listening_channels()")))
  (execute! pg "reset all" "unlisten *")
  (check-equal? '(ran open) (list (run pg "begin") (link-transaction pg)))
  (check-equal? 'ran (run pg "set local work_mem = '8MB'"))
  (check-equal? "8MB" (one pg "show work_mem"))
  (execute! pg "insert into t values (4, 4)")
  (check-equal? '(ran idle "4") (list (run pg "commit") (link-transaction pg) (one pg "select count(*) from t")))
  (execute! pg "delete from t where id = 4"))

(define (touches link sql) (map (lambda (t) (list (touched-verb t) (touched-table t) (touched-rows t))) (link-touched link sql)))

(test "what a statement would write is told without running it"
  (check-equal? '((delete "t" 3)) (touches pg "delete from t"))
  (check-equal? '((insert "under" 3) (update "t" 1)) (touches pg "with x as (update t set n = 0 where id = 1 returning id) insert into under select id + 10, id from t"))
  (check-equal? '("Odd one" "a.b\"c") (let ([t (car (link-touched pg "insert into \"Odd one\".\"a.b\"\"c\" values (1)"))]) (list (touched-schema t) (touched-table t))))
  (check-equal? '(() () ()) (map (lambda (sql) (touches pg sql)) '("select * from t" "drop table t" "nonsense")))
  (check-equal? '((delete "t" #f) (delete "under" #f)) (touches lite "delete from t where id = 1"))
  (check-equal? #t (and (member '(drop-table "under" #f) (touches lite "drop table under")) #t))
  (check-equal? '((alter-table "t" #f)) (list-head (touches lite "alter table t add column c") 1))
  (check-equal? '(() ()) (map (lambda (sql) (touches lite sql)) '("select * from t" "nonsense")))
  (on-both (lambda (link) (check-equal? "3" (one link "select count(*) from t")))))

(test "a parameter's type is asked of the server, which leaves nothing behind"
  (define sql "select * from t where id = $1 and n > $2 and $3::text[] is null")
  (define (types) (link-parameter-types pg sql 3))
  (check-equal? '("integer" "integer" "text[]") (types))
  (check-equal? '("integer" "integer" "text[]") (types))
  (execute! pg "begin")
  (check-equal? '("integer" "integer" "text[]") (types))
  (check-equal? '(missing 7) (guard (c [(failure? c) (list (failure-kind c) (failure-offset c))]) (link-parameter-types pg "select nothing from t where id = $1" 1)))
  (check-equal? 'open (link-transaction pg))
  (execute! pg "rollback")
  (check-equal? '(#f #f) (link-parameter-types lite "select ? + ?" 2)))

(test "a statement that names its parameters itself is sent with their values"
  (define (answer link sql values) (let ([found #f]) (link-run link (numbered-text sql values) (lambda (rows) (set! found (rows-row rows 0)) #t)) found))
  (check-equal? '#("6" "x" #f) (answer pg "select $1::int + $1::int, $2::text, $3::text" '("3" "x" #f)))
  (check-equal? '#(6 "" #f) (answer lite "select ?1 + ?1, :b, @c" '(3 "" #f))))

(test "a failure inside a function says where, and a column says what table it is from"
  (execute! pg "create function bad() returns int language plpgsql as 'begin return 1 / 0; end'")
  (let ([c (guard (c [(failure? c) c]) (link-run pg "select bad()"))])
    ;; PostgreSQL 18 names the expression as PL/pgSQL's.
    (let ([version (let ([found #f]) (link-run pg "select current_setting('server_version_num')::int" (lambda (rows) (set! found (string->number (vector-ref (rows-row rows 0) 0))) #t)) found)])
      (check-equal? (list #f (format "~a expression \"1 / 0\"\nPL/pgSQL function bad() line 1 at RETURN" (if (>= version 180000) "PL/pgSQL" "SQL")))
        (list (failure-offset c) (failure-context c)))))
  (let ([columns #f])
    (link-run pg "select t.id, t.n + 1 as more, u.t as other from t join under u on u.t = t.id" (lambda (rows) (set! columns (vector->list (rows-columns rows))) #t))
    (check-equal? '(#t #f #t) (map (lambda (c) (and (column-origin c) #t)) columns))
    (check-equal? '(1 2) (map (lambda (c) (cdr (column-origin c))) (list (car columns) (caddr columns))))))
