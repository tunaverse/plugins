#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (views) (layout) (sql)
        (database) (database definitions) (database connections) (database effects) (database session) (database editor) (database runs) (database results) (database-test server) (database-test shop))

(database-test/shop:make!)
(database-test/server:psql "shop" "create role limited" "grant select on blank to limited"
  "create function tenant(t text) returns text language sql as 'select set_config(''app.tenant'', t, false)'"
  "create function count_of() returns bigint language sql stable as 'select count(*) from blank'")

(define press! database-test/shop:press!)
(define sql! database-test/shop:sql!)
(define run! database-test/shop:run-buffer!)
(define runs database-test/shop:runs)
(define texts database-test/shop:texts)
(define refused-by database-test/shop:refused-by)
(define (editor) (database/editor:of (buffers:find "a.sql")))
(define (postgres . statements) (let ([text (apply database-test/server:psql "shop" statements)]) (if (string=? text "") "" (substring text 0 (- (string-length text) 1)))))
(define (rows) (postgres "select coalesce(string_agg(id || ':' || coalesce(why, 'NULL'), ' ' order by id), '') from blank"))

(define (contains? text part)
  (let ([n (string-length part)]) (and text (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1))))))))
(define (check-says text . parts) (check-equal? (list text '()) (list text (filter (lambda (part) (not (contains? text part))) parts))))

(define (cut!)
  (database-test/shop:terminate-backends!)
  (test-runner:wait-until (lambda () (unless (database/editor:loss (editor)) (database/editor:look-now! (editor))) (test-user:settle) (or (database/editor:loss (editor)) (not (database/editor:connected? (editor))))))
  ;; A session is lost before its buffer has been told of it.
  (test-user:settle))

(define (check-held! setting . names)
  (run! "pg" "a.sql" setting)
  (cut!)
  (database-test/shop:wait-until (lambda () (database/editor:loss (editor))))
  (sql! "pg" "a.sql" "delete from blank")
  (apply check-says (refused-by (lambda () (press! "C-c C-c"))) "what was set is gone" "C-c C-i goes on" names)
  (press! "C-c C-i"))

(test "only what is known to read is taken for reading, and anything else for what may have written"
  (define (taken sql) (list sql (and (read-shaped? sql 'postgres) #t)))
  (for-each
    (lambda (sql) (check-equal? (list sql #t) (taken sql)))
    '("select 1" "(select 1) union (select 2)" "with x as (select 1) select * from x" "values (1)" "table orders" "show work_mem" "explain select 1" "explain (verbose) select 1"))
  (for-each
    (lambda (sql) (check-equal? (list sql #f) (taken sql)))
    '("explain analyze create table made_a as select 1 as x" "explain (analyze) create materialized view made_m as select 1 as x"
      "prepare p(int) as insert into blank values ($1)" "explain analyze execute p (80)" "execute p (80)" "explain analyze select 1" "explain analyse select 1"
      "explain delete from blank" "select 1 into made" "with x as (delete from blank returning *) select * from x" "select * from blank for update"
      "create table made (x int)" "call p()" "copy blank to stdout" "vacuum" "refresh materialized view made_m" "do $$ begin end $$" "a_word_of_tomorrow")))

(test "what a session was set to by any means is said to be gone with it"
  (postgres "insert into blank values (1, 'precious')")
  (check-held! "set role limited" "(set role limited)")
  (check-held! "set session authorization limited")
  (check-held! "set app.tenant = 'acme'" "(set app.tenant = 'acme')")
  (check-held! "select set_config('role', 'limited', false)")
  (check-held! "select set_config('app.tenant', 'acme', false)")
  (check-held! "select tenant('acme')")
  (check-held! "select * from blank where why = tenant('acme')")
  (check-held! "do $$ begin perform set_config('app.tenant', 'acme', false); end $$")
  (check-held! "begin;\nset app.tenant = 'acme';\ncommit;")
  (check-equal? "1:precious" (rows)))

(test "a question the server could not be asked counts as something held"
  (run! "pg" "a.sql" "insert into blank values (2, 'x');\nselect pg_terminate_backend(pg_backend_pid());")
  (database-test/shop:wait-until (lambda () (not (database/runs:working? (editor)))))
  (check (database/editor:loss (editor)))
  (press! "C-c C-i"))

(test "after writes and reads that set nothing, a lost connection stops nothing"
  (for-each
    (lambda (text)
      (run! "pg" "a.sql" text)
      (cut!)
      (check-equal? (list text #f) (list text (database/editor:loss (editor)))))
    '("update blank set why = 'y' where id = 2"
      "create table other_blank (id int)"
      "select count(*), now() from blank"
      "begin;\nset app.tenant = 'acme';\nrollback;"))
  (run! "pg" "a.sql" "delete from blank where id = 2")
  (check-equal? "1:precious" (rows)))

(test "after any statement that is not a plain read, a session is not closed for being idle"
  (advice-add! database/session:make (lambda (next name driver opening . idle) (next name driver opening 1)))
  (let ([connected (lambda (name) (database/editor:connected? (database/editor:of (buffers:find name))))])
    (for-each
      (lambda (name text) (run! "pg" name text))
      '("wrote.sql" "counted.sql" "slept.sql" "locked.sql" "read.sql")
      '("update blank set why = why where id = 1" "select count_of()" "select pg_sleep(0.01)" "select pg_advisory_lock(7)" "select count(*), now() from blank"))
    (test-runner:wait-until (lambda () (test-user:settle) (not (connected "read.sql"))))
    ;; It was run after the others, which would have closed before it.
    (check-equal? '(#t #t #t #t) (map connected '("wrote.sql" "counted.sql" "slept.sql" "locked.sql")))))
