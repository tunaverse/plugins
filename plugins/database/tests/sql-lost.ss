#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (echo-area) (sql)
        (database) (database definitions) (database connections) (database session) (database table) (database grid) (database editor) (database runs) (database results) (database-test server) (database-test shop) (database-test relay))

(database-test/shop:make!)
(database-test/server:psql "postgres" "alter system set max_prepared_transactions = 2")
(database-test/server:stop-postgres!)
(database-test/server:start-again!)
(database-test/server:psql "shop" "create table tough (id int)"
  "create function tough() returns int language plpgsql as 'begin insert into tough values (1); begin perform pg_sleep(60); exception when query_canceled then null; end; return 1; end'")
(define relay (database-test/relay:start-relay!))
(on-exit (lambda () (database-test/relay:stop-relay! relay)))
(database/definitions:put! (database/definitions:make "live" 'postgres (database-test/server:settings "shop") 'direct 'production 'file))
(database/definitions:put! (database/definitions:make "far" 'postgres (database-test/relay:relay-settings relay "shop") 'direct 'development 'file))

(define press! database-test/shop:press!)
(define type! database-test/shop:type!)
(define sql! database-test/shop:sql!)
(define run! database-test/shop:run-buffer!)
(define runs database-test/shop:runs)
(define message database-test/shop:message)
(define rows database-test/shop:result-rows)
(define texts database-test/shop:texts)
(define bars database-test/shop:bars)
(define refused-by database-test/shop:refused-by)
(define (editor) (database/editor:of (buffers:find "a.sql")))
(define (postgres . statements) (let ([text (apply database-test/server:psql "shop" statements)]) (if (string=? text "") "" (substring text 0 (- (string-length text) 1)))))
(define (question) (let ([found (texts "minibuffer-question")]) (and (pair? found) (car found))))
(define (answer! text) (type! text) (press! "RET"))
(define (toggle-writes!) (press! "C-c ? @ w"))
(define (blank) (postgres "select coalesce(string_agg(id::text, ' ' order by id), '') from blank"))
(define (clear!) (postgres "delete from blank"))

(define (contains? text part)
  (let ([n (string-length part)]) (and text (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1))))))))
(define (check-says text . parts) (check-equal? (list text '()) (list text (filter (lambda (part) (not (contains? text part))) parts))))
(define (check-not-says text . parts) (check-equal? (list text '()) (list text (filter (lambda (part) (contains? text part)) parts))))

;; Cuts every connection, and has the buffer look, which it does by itself
;; within ten seconds.
(define (cut!)
  (database-test/shop:terminate-backends!)
  (test-runner:wait-until (lambda () (unless (database/editor:loss (editor)) (database/editor:look-now! (editor))) (test-user:settle) (or (database/editor:loss (editor)) (not (database/editor:connected? (editor))))))
  ;; A session is lost before its buffer has been told of it.
  (test-user:settle))

(define (settled?) (let ([l (database/editor:loss (editor))]) (not (and l (database/editor:unsettled? l)))))

(define (lose!)
  (cut!)
  (database-test/shop:wait-until (lambda () (database/editor:loss (editor))))
  (test-runner:wait-until (lambda () (test-user:settle) (settled?))))

;;; A COMMIT without its answer

(define (cut-commit! how)
  (database-test/relay:relay-how-set! relay how)
  (run! "far" "a.sql" "begin;\ninsert into blank values (1, 'x');\ncommit;"))

(test "a COMMIT whose answer was lost is asked about, and what it wrote is said to be there"
  (database-test/shop:open! "far" "blank")
  (cut-commit! 'answer)
  (test-runner:wait-until (lambda () (test-user:settle) (not (database/editor:unsettled? (database/editor:loss (editor))))))
  (check-equal? "1" (blank))
  (check-equal? '("begin" "insert blank1 row, committed" "commit") (runs))
  (check-says (message) "before the server said whether the transaction was committed" "Asked since, it says yes" "Nothing of it needs to be run again")
  (check-not-says (message) "did not happen" "run it from")
  (press! "C-c C-i")
  (check-says (database-test/shop:said) "The transaction was committed")
  (check-equal? #f (database/editor:loss (editor)))
  (clear!))

(test "a COMMIT that never reached the server is asked about, and said not to have happened"
  (cut-commit! 'request)
  (test-runner:wait-until (lambda () (test-user:settle) (not (database/editor:unsettled? (database/editor:loss (editor))))))
  (check-equal? "" (blank))
  (check-equal? '("begin" "insert blankundone" "commitconnection lost") (runs))
  (check-says (message) "Asked since, it says no" "“insert blank” did not happen" "run it from “begin”")
  (press! "C-c C-i"))

(test "until the server can be asked nobody says what became of it, and nothing is run"
  (cut-commit! 'last)
  (test-runner:wait-until (lambda () (test-user:settle) (condition? (database/editor:loss-asked (database/editor:loss (editor))))))
  (check-equal? '("begin" "insert blanknot known whether committed" "commitconnection lost") (map (lambda (text) (if (contains? text "not known") "insert blanknot known whether committed" text)) (runs)))
  (check-says (message) "It could not be asked" "Do not run any of it again before it is known" "Ask the server again")
  (check-says (car (bars)) "Not known yet whether it was committed")
  (sql! "far" "a.sql" "insert into blank values (2, 'x')")
  (check-says (refused-by (lambda () (press! "C-c C-c"))) "It is not known yet whether the transaction on far was committed" "C-c C-i asks the server")
  (check-equal? "1" (blank))
  (database-test/relay:relay-open?-set! relay #t)
  (press! "C-c C-i")
  (check-says (database-test/shop:said) "The transaction was committed")
  (press! "C-c C-c")
  (check-equal? "1 2" (blank))
  (clear!))

;;; The rest of what was lost

(test "no statement of a lost transaction runs alone: asked for a value, asked whether it may write, or run again"
  (run! "pg" "a.sql" "begin;\ninsert into blank values (1, 'one');")
  (sql! "pg" "a.sql" "insert into blank values (2, :why)")
  (press! "C-c C-c")
  (lose!)
  (check-says (refused-by (lambda () (answer! "two"))) "was lost with its connection")
  (press! "C-c C-i")
    (run! "pg" "a.sql" "begin;\ninsert into blank values (1, 'one');\ninsert into blank values (3, 'x')")
  (lose!)
  (press! "C-c C-z")
  (check-says (refused-by (lambda () (press! "g"))) "was lost with its connection")
  (check-equal? #f (question))
  (press! "C-c C-i")
  (sql! "live" "a.sql" "begin")
  (toggle-writes!) (answer! "yes")
  (press! "C-c C-c")
  (run! "live" "a.sql" "insert into blank values (1, 'one')")
  (answer! "yes")
  (run! "live" "a.sql" "insert into blank values (2, 'two')")
  (check-says (question) "Insert about 1 row into blank")
  (lose!)
  (answer! "yes")
  (check-equal? '("begin" "insert blankundone" "insert blanknot run") (runs))
  (press! "C-c C-i")
  (toggle-writes!)
  (check-equal? "" (blank)))

(test "a value asked for in a lost transaction is not sent though the buffer was connected again meanwhile"
  (run! "pg" "a.sql" "begin")
  (sql! "pg" "a.sql" "insert into blank values (2, :why)")
  (press! "C-c C-c")
  (lose!)
  (let ([task (spawn-task (lambda (restore) (database/editor:connect-again! (editor))))])
    (test-runner:wait-until (lambda () (test-user:settle) (not (database/editor:loss (editor)))))
    (check-says (refused-by (lambda () (answer! "two"))) "lost or changed since")
    (join-task task))
  (check-equal? "" (blank)))

(test "what follows a transaction that Disconnect ended does not run alone"
  (run! "pg" "a.sql" "begin;\ninsert into blank values (1, 'x')")
  (press! "C-c ? @ d") (answer! "yes")
  (check-says (message) "The connection was ended at" "“insert blank” did not happen")
  (sql! "pg" "a.sql" "insert into blank values (2, 'x')")
  (check-says (refused-by (lambda () (press! "C-c C-c"))) "The transaction on pg ended with its connection")
  (press! "C-c C-i")
  (press! "C-c C-c")
  (check-equal? "2" (blank))
  (clear!))

(test "what was set on a lost connection is said to be gone, and nothing runs until the user goes on; else a connection is made anew in silence"
  (postgres "create schema other" "create table other.blank (id int, why text)" "insert into other.blank values (1, 'other')" "insert into blank values (1, 'public')")
  (run! "pg" "a.sql" "select 1")
  (cut!)
  (run! "pg" "a.sql" "select 2")
  (check-equal? '(("2")) (rows 1))
  (run! "pg" "a.sql" "set search_path = other;\nset local work_mem = '5MB'")
  (lose!)
  (test-runner:wait-until (lambda () (test-user:settle) (database/editor:connected? (editor))))
  (test-user:settle)
  (check-says (car (texts "database-strip")) "Connected anew: what was set is gone (set search_path = other)." "Go on")
  (sql! "pg" "a.sql" "delete from blank where id = 1")
  (check-says (refused-by (lambda () (press! "C-c C-c"))) "what was set is gone (set search_path = other)" "C-c C-i goes on")
  (check-equal? "1" (blank))
  (press! "C-c C-i")
  (press! "C-c C-c")
  (check-equal? '("delete blank1 row, committed") (runs))
  ;; A function can set what no statement names, and a reset leaves nothing.
  (run! "pg" "a.sql" "select set_config('search_path', 'other', false)")
  (lose!)
  (check-says (database/editor:loss-text (editor) (database/editor:loss (editor))) "what was set is gone.")
  (press! "C-c C-i")
  (run! "pg" "a.sql" "set search_path = other;\nreset search_path;")
  (cut!)
  (check-equal? #f (database/editor:loss (editor)))
  (run! "pg" "a.sql" "begin;\nset search_path = other;\nrollback")
  (check-equal? #f (database/editor:link (editor))))

;;; What is said of a transaction

(test "after a write that was refused, the statement undone alone is never one before it"
  (sql! "live" "a.sql" "begin")
  (toggle-writes!) (answer! "yes")
  (press! "C-c C-c")
  (run! "live" "a.sql" "insert into blank values (3, 'wanted')") (answer! "yes")
  (run! "live" "a.sql" "insert into blank values (4, 'not wanted')") (answer! "no")
  (check-says (car (bars)) "In transaction, 1 statement")
  (press! "C-c C-t z")
  (check-says (database-test/shop:said) "Undid “insert blank”")
  (check-equal? '("begin" "insert blankundone" "insert blanknot run") (runs))
  (press! "C-c C-t c")
  (check-equal? "" (blank))
  (toggle-writes!))

(test "ROLLBACK AND CHAIN undoes what was open, and the transaction after it is another"
  (run! "pg" "a.sql" "begin;\ninsert into blank values (5, 'x');\nrollback and chain;\ninsert into blank values (6, 'y');\ncommit;")
  (check-equal? '("begin" "insert blankundone" "rollback" "insert blank1 row, committed" "commit") (runs))
  (check-equal? "6" (blank))
  (clear!))

(test "a savepoint is gone back to, given back and told apart by its name as the database reads it"
  (run! "pg" "a.sql" "begin;\nsavepoint A;\ninsert into blank values (1, 'x');\nsavepoint \"A\";\ninsert into blank values (2, 'x');\nROLLBACK WORK TO SAVEPOINT \"A\";\nrelease a;")
  (check-equal? '("1 row, not committed" "undone") (map (lambda (text) (substring text 12 (string-length text))) (filter (lambda (text) (contains? text "insert blank")) (runs))))
  (check-equal? '() (database/editor:savepoints (editor)))
  (press! "C-c C-t c")
  (check-equal? "1" (blank))
  (clear!))

(test "the savepoint that began a transaction in SQLite commits it as it is given back"
  (run! "lite" "a.sql" "savepoint s;\ninsert into blank values (1, 'x');\nrelease s;")
  (check-equal? '("savepoint s" "insert blank1 row, committed" "release") (map (lambda (text) (if (contains? text "release") "release" text)) (runs)))
  (check-equal? #f (database/editor:transaction (editor)))
  (run! "lite" "a.sql" "delete from blank"))

(test "SET TRANSACTION can follow BEGIN and another SET, where writes are asked about too, and a SET with a mistake is undone alone"
  (run! "pg" "a.sql" "begin;\nset work_mem = '5MB';\nset transaction isolation level serializable;\nshow transaction_isolation;")
  (check-equal? '(("serializable")) (rows 1))
  (run! "pg" "a.sql" "set statement_timeot = 5")
  (check-equal? 'failed (database/editor:transaction (editor)))
  (press! "C-c C-t z")
  (check-equal? 'open (database/editor:transaction (editor)))
  (press! "C-c C-t k")
  (sql! "live" "a.sql" "begin;\nset transaction isolation level serializable;\nshow transaction_isolation;")
  (toggle-writes!) (answer! "yes")
  (press! "C-c C-b")
  (check-equal? '(("serializable")) (rows 1))
  (press! "C-c C-t k")
  (toggle-writes!))

(test "what a statement made is told, by CREATE TABLE AS and SELECT INTO too"
  (run! "pg" "a.sql" "create table made as select 1 as a;\nselect 2 as a into made_too;\nexplain analyze insert into blank values (7, 'x')")
  (check-equal? '(#t #t #t) (map (lambda (text) (contains? text "committed")) (runs)))
  (sql! "pg" "a.sql" "select * from made_⌁")
  (press! "C-M-i")
  (check-equal? "select * from made_too" (sql:buffer-text (buffers:find "a.sql")))
  (run! "pg" "a.sql" "begin;\ncreate table made_last as select 1 as a;\nrollback;")
  (check-equal? "create table made_lastundone" (cadr (runs)))
  (clear!))

(test "nothing is said to be unchanged that may not be"
  (postgres "create procedure half() language plpgsql as 'begin insert into blank values (8, ''y''); commit; raise exception ''no''; end'")
  (run! "pg" "a.sql" "call half()")
  (check-equal? "8" (blank))
  (check-not-says (message) "Nothing was changed")
  (check-says (message) "What it had committed itself before that stays")
  (run! "lite" "a.sql" "insert or fail into blank values (31, 'a'), (32, 'b'), (31, 'c')")
  (check-not-says (message) "Nothing was changed")
  (check-says (message) "What it had written before it failed stays")
  (run! "lite" "a.sql" "insert into blank values (33, 'a'), (31, 'c')")
  (check-says (message) "Nothing was changed")
  (run! "lite" "a.sql" "select count(*) from blank")
  (check-equal? '(("2")) (rows 1))
  (run! "lite" "a.sql" "delete from blank")
  (clear!))

;;; What Tuna asks beside the user's statements

(test "names that cannot be read leave the user's transaction as it was"
  (postgres "do $$ begin for i in 1..400 loop execute format('create table bulk_%s (id int primary key, a text, b text)', i); end loop; end $$")
  ;; The names are read with their foreign keys, which the lock keeps from
  ;; being read; creating a table with no constraint needs none.
  (database-test/shop:with-locked "pg_catalog.pg_constraint"
    (lambda ()
      (run! "pg" "a.sql" "begin;\nset local lock_timeout = '200ms';\ncreate table while_short (a int);")
      (check-equal? 'open (database/editor:transaction (editor)))))
  (run! "pg" "a.sql" "insert into while_short values (1);\ncommit;")
  (check-equal? "1" (postgres "select a from while_short")))

(test "Stop ends the statement it is said of, though the session is at something else"
  (sql! "pg" "a.sql" "select count(*) from orders, pg_sleep(60)")
  (press! "C-c C-p")
  (test-user:press! "m")
  (test-runner:wait-until (lambda () (equal? "1" (postgres "select count(*) from pg_stat_activity where state = 'active' and query like 'explain (analyze%'"))))
  (let ([b (buffers:find "a.sql")] [plan (views:buffer (layout:selected-view))])
    (layout:switch-to-buffer b)
    (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) "insert into blank values (9, 'stopped')")
    (views:set-point! (layout:selected-view) 3)
    (test-user:settle)
    (test-user:press! "C-c C-c")
    (test-runner:wait-until (lambda () (database/runs:running (editor))))
    (test-user:press! "C-c C-k")
    (test-runner:wait-until (lambda () (test-user:settle) (equal? '("insert blankstopped") (runs))))
    ;; The plan goes on, and is stopped where it is.
    (check-equal? "1" (postgres "select count(*) from pg_stat_activity where state = 'active' and query like 'explain (analyze%'"))
    (layout:reset-layout)
    (layout:switch-to-buffer plan)
    (press! "C-c C-k"))
  (check-equal? "" (blank)))

;;; Another connection meanwhile

(test "results and plans stand under the connection they are of, and are not run again on another"
  (run! "pg" "a.sql" "update odd set v = 'x' where id = 1")
  (press! "C-c C-z")
  (database/editor:tie! (buffers:find "a.sql") '("live" . #f))
  (test-user:settle)
  (check-says (car (bars)) "live")
  (check-says (cadr (bars)) "pg" "development")
  (check-not-says (cadr (bars)) "live")
  (check-says (refused-by (lambda () (press! "g"))) "This ran on pg, and a.sql runs on live by now")
  (sql! "pg" "a.sql" "select count(*) from orders")
  (press! "C-c C-p")
  (database/editor:tie! (buffers:find "a.sql") '("live" . #f))
  (test-user:settle)
  (check-says (cadr (bars)) "pg" "development")
  (check-says (refused-by (lambda () (press! "m"))) "This is of pg, and a.sql runs on live by now"))

(test "a buffer that is killed while its question is open sends nothing and keeps no session"
  (sql! "pg" "gone.sql" "insert into blank values (2, :why)")
  (press! "C-c C-c")
  (check-says (question) "why (")
  (let ([before (length (database/connections:sessions (car (database/connections:all))))])
    (buffers:kill! (buffers:find "gone.sql"))
    (database-test/shop:rest!)
    (check-equal? #f (question))
    (check (<= (length (database/connections:sessions (car (database/connections:all)))) before)))
  (sql! "live" "gone.sql" "insert into blank values (3, 'x')")
  (toggle-writes!) (answer! "yes")
  (press! "C-c C-c")
  (check-says (question) "Insert about 1 row")
  (buffers:kill! (buffers:find "gone.sql"))
  (database-test/shop:rest!)
  (check-equal? #f (question))
  (check-equal? "" (blank))
  (sql! "live" "a.sql" "")
  (toggle-writes!))

;;; A session that the buffer has left

(define (send-stalled! text written?)
  (database-test/relay:relay-how-set! relay 'stall)
  (sql! "far" "a.sql" text)
  (test-user:press! "C-c C-b")
  (test-runner:wait-until written?)
  (test-user:settle))

(define (leave!)
  (database/editor:leave-session! (editor))
  (database-test/shop:wait-until (lambda () (not (database/runs:working? (editor))))))

(test "a COMMIT whose buffer turned away before the answer is asked about, not said to have changed nothing"
  (send-stalled! "begin;\ninsert into blank values (1, 'x');\ncommit;" (lambda () (equal? "1" (blank))))
  (leave!)
  (database-test/shop:wait-until (lambda () (equal? '("begin" "insert blank1 row, committed" "commit") (runs))))
  (check-says (message) "asked again afterwards: what the transaction wrote is there")
  (check-not-says (message) "Nothing was changed")
  (clear!))

(test "a statement outside a transaction whose buffer turned away before the answer is not known"
  (send-stalled! "insert into blank values (2 /* commit */, 'x')" (lambda () (equal? "2" (blank))))
  (leave!)
  (check-equal? '("insert blankconnection lost") (runs))
  (check-says (message) "It is not known whether it was done" "Look before you run it again")
  (check-not-says (message) "Nothing was changed")
  (clear!))

(test "an answer that comes after the buffer turned away is the statement's all the same"
  (sql! "pg" "a.sql" "select tough()")
  (test-user:press! "C-c C-c")
  (test-runner:wait-until (lambda () (test-user:settle) (equal? "1" (postgres "select count(*) from pg_stat_activity where state = 'active' and query like 'select tough%'"))))
  (leave!)
  (check-equal? '(done) (map database/runs:entry-state (database/runs:run-entries (database/runs:latest (editor)))))
  (check-says (message) "Done after")
  (check-equal? "1" (postgres "select count(*) from tough")))

;;; What is said of a transaction that did not reach its end

(test "after a transaction rolled back, a lost statement is not said to be part of it"
  (database-test/relay:relay-how-set! relay 'answer)
  (run! "far" "a.sql" "begin;\ninsert into blank values (1, 'tried');\nrollback;\ninsert into blank values (2 /* commit */, 'kept');")
  (database-test/shop:wait-until (lambda () (not (database/runs:working? (editor)))))
  (check-equal? "2" (blank))
  (check-says (message) "It is not known whether it was done")
  (check-not-says (message) "none of that happened")
  (guard (c [#t #f]) (press! "C-c C-i"))
  (clear!))

(test "a lost statement is not taken for one that only reads by its first word"
  (for-each
    (lambda (text)
      (database-test/relay:relay-how-set! relay 'answer)
      (run! "far" "a.sql" text)
      (database-test/shop:wait-until (lambda () (not (database/runs:working? (editor)))))
      (check-says (message) "It is not known whether it was done")
      (check-not-says (message) "ends the statement when it notices")
      (when (database/editor:loss (editor)) (press! "C-c C-i")))
    '("with x as (insert into blank values (3 /* commit */, 'cte') returning id) select * from x"
      "explain analyze delete from blank /* commit */"
      "explain analyze create table made_by_explain as select 1 /* commit */ as x"))
  (clear!))

(test "until the server can be asked, a transaction lost with its connection is not said to have been undone"
  (run! "far" "a.sql" "begin;\ninsert into blank values (4, 'x');")
  (database-test/relay:relay-open?-set! relay #f)
  (cut!)
  (test-runner:wait-until (lambda () (test-user:settle) (condition? (database/editor:loss-asked (database/editor:loss (editor))))))
  (check-says (message) "It could not be asked")
  (check-not-says (message) "did not happen")
  (database-test/relay:relay-open?-set! relay #t)
  (press! "C-c C-i")
  (check-says (message) "It did not happen")
  (check-equal? "" (blank))
  (when (database/editor:loss (editor)) (press! "C-c C-i")))

(test "a COMMIT of a transaction that the server has no number for and never heard of is not said to have happened"
  (database-test/relay:relay-how-set! relay 'request)
  (run! "far" "a.sql" "begin;\nset search_path = public;\ncommit;")
  (test-runner:wait-until (lambda () (test-user:settle) (settled?)))
  (check-says (message) "cannot be told")
  (check-not-says (message) "it says yes")
  (press! "C-c C-i"))

(test "a PREPARE TRANSACTION whose answer was lost does not hold the buffer until somebody ends it"
  (database-test/relay:relay-how-set! relay 'answer)
  (run! "far" "a.sql" "begin;\ninsert into blank values (6, 'x');\nprepare transaction 'commit_later';")
  (test-runner:wait-until (lambda () (test-user:settle) (settled?)))
  (check-equal? "1" (postgres "select count(*) from pg_prepared_xacts"))
  (check-says (message) "cannot be told")
  (check-not-says (message) "is asked again")
  (press! "C-c C-i")
  (run! "far" "a.sql" "commit prepared 'commit_later'")
  (check-equal? "6" (blank))
  (clear!))

(test "a stop outside a transaction says nothing of one that was rolled back before it"
  (sql! "pg" "a.sql" "begin;\ninsert into blank values (5, 'x');\nrollback;\nselect pg_sleep(60);")
  (test-user:press! "C-c C-b")
  (test-runner:wait-until (lambda () (test-user:settle) (equal? "1" (postgres "select count(*) from pg_stat_activity where state = 'active' and query like 'select pg_sleep%'"))))
  (press! "C-c C-k")
  (check-says (message) "Stopped after" "Nothing was changed")
  (check-not-says (message) "whole transaction"))
