#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (echo-area) (sql)
        (database) (database definitions) (database connections) (database session) (database table) (database grid) (database editor) (database runs) (database results) (database plan) (database history) (options) (completion) (database-test server) (database-test shop))

(database-test/shop:make!)
(database/definitions:put! (database/definitions:make "live" 'postgres (database-test/server:settings "shop") 'direct 'production 'file))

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


(define (entry) (car (reverse (database/runs:run-entries (database/runs:latest (editor))))))

;;; Values

(test "no value is sent that the user did not give, whatever the server can say of its type"
  (postgres "insert into blank values (5, 'five')")
  (sql! "pg" "a.sql" "create table made as select * from customers where id = :id")
  (press! "C-c C-c")
  (check-says (question) "id (C-c C-n for NULL)")
  (answer! "3")
  (check-equal? "1" (postgres "select count(*) from made"))
  (sql! "pg" "a.sql" "explain analyze update blank set why = :why where id = 5")
  (press! "C-c C-c")
  (check-says (question) "why (")
  (press! "C-g")
  (sql! "pg" "a.sql" "select :n::int as n into made_of")
  (press! "C-c C-c") (answer! "7")
  (check-equal? "7" (postgres "select n from made_of"))
  ;; The table is locked for longer than the user lets a statement wait.
  (run! "pg" "a.sql" "set lock_timeout = '200ms'")
  (sql! "pg" "a.sql" "update blank set why = :why where id = 5")
  (database-test/shop:with-locked "blank"
    (lambda ()
      (press! "C-c C-c")
      (check-says (question) "why (C-c C-n for NULL)")
      (press! "C-g")))
  (check-equal? "five" (postgres "select why from blank where id = 5"))
  (press! "C-c C-c")
  (check-says (question) "why (text")
  (answer! "changed")
  (check-equal? "changed" (postgres "select why from blank where id = 5"))
  (clear!))

(test "? and $1 are asked for again in each statement, which the prompt names; a :name keeps its value"
  (run! "lite" "a.sql" "create table asked (id integer);\ncreate table other (id integer);\ninsert into other values (1), (2)")
  (sql! "lite" "a.sql" "insert into asked values (?);\ndelete from other where id = ?;")
  (press! "C-c C-b")
  (check-says (question) "Statement 1, insert asked: ?1 (")
  (answer! "1")
  (check-says (question) "Statement 2, delete other: ?1 (")
  (answer! "2")
  (run! "lite" "a.sql" "select id from other")
  (check-equal? '(("1")) (rows 5))
  (run! "lite" "a.sql" "drop table asked;\ndrop table other")
  (sql! "pg" "a.sql" "select $1::int as first;\nselect $1::int as second;")
  (press! "C-c C-b")
  (check-says (question) "Statement 1, select: $1 (")
  (answer! "7")
  (check-says (question) "Statement 2, select: $1 (")
  (answer! "8")
  (check-equal? '(("8")) (rows 1))
  (sql! "pg" "a.sql" "select :both::int;\nselect :both::int as again;")
  (press! "C-c C-b")
  (check-says (question) "Statement 1, select: both (")
  (answer! "9")
  (check-equal? #f (question))
  (check-equal? '(("9")) (rows 1)))

(test "after NULL, the prompt does not let RET pass for NULL"
  (sql! "pg" "a.sql" "select :maybe::text is null")
  (press! "C-c C-c")
  (press! "C-c C-n")
  (press! "C-c C-c")
  (check-says (question) "maybe (text, C-c C-n for NULL, as last time), RET for an empty string: ")
  (press! "C-g"))

(test "a mistake is told before its values are asked for, where it is, and leaves the transaction open"
  (run! "pg" "a.sql" "begin")
  (sql! "pg" "a.sql" "select id, nothing from orders where id = :id")
  (press! "C-c C-c")
  (check-equal? #f (question))
  (check-equal? '("begin" "selectfailed") (map (lambda (text) (if (contains? text "failed") "selectfailed" text)) (runs)))
  (check-says (message) "column \"nothing\" does not exist" "Line 1, column 12")
  (check-equal? 'open (database/editor:transaction (editor)))
  (press! "C-c C-t k"))

(test "the $1 of a function and of a prepared statement is its own"
  (run! "pg" "a.sql" "create function plus(int) returns int language sql return $1 + 1;\nprepare p (int) as select $1 + 1;\nexecute p(4)")
  (check-equal? '(("5")) (rows 1)))

(test "a value that is not of its type is said to be wrong, where it stands, and kept out of the history"
  (sql! "pg" "a.sql" "select 1,\n  :who::int")
  (press! "C-c C-c")
  (answer! "Alice Secretname")
  (check-says (message) "The value given for who is no integer" "invalid input syntax" "Line 2, column 3")
  (check-not-says (message) "inside a function")
  (check-equal? '("failed, SQLSTATE 22P02") (map caddr (filter (lambda (item) (contains? (car item) ":who")) (database/history:items "pg"))))
  (check-equal? #f (contains? (call-with-port (open-input-file (string-append (getenv "HOME") "/.local/share/tuna/database/history/pg")) get-string-all) "Secretname")))

(test "no statement with a secret in a string is kept"
  (run! "pg" "a.sql" "select 'host=db password = hunter2' as a;\nselect 'postgres://app:hunter2@db/shop' as b;\nselect 'the password of a@b' as c")
  (check-equal? '("select 'the password of a@b' as c") (filter (lambda (sql) (contains? sql " as ")) (list-head (map car (database/history:items "pg")) 1)))
  (check-equal? '() (filter (lambda (sql) (contains? sql "hunter2")) (map car (database/history:items "pg")))))

(test "history is searched in all of a statement, and shows where it was found"
  (run! "pg" "a.sql" "select id, customer_id, status, total, note, details, id + 1 as next, id - 1 as before from orders where note = 'NEEDLE'")
  (sql! "pg" "a.sql" "")
  (press! "C-c M-p")
  (type! "needle")
  (let ([s (views:with-view (layout:selected-view) (completion:current-session))])
    (check-says (completion:row-text s (completion:selected s)) "NEEDLE" "…"))
  (press! "RET")
  (check-says (sql:buffer-text (buffers:find "a.sql")) "select id, customer_id" "NEEDLE"))

(test "what only psql runs is refused in words of its own"
  (sql! "pg" "a.sql" "select 1;\ncopy orders to stdout")
  (check-says (refused-by (lambda () (press! "C-c C-b"))) "Line 2 is a COPY to the client, which psql runs")
  (sql! "pg" "a.sql" "select :\"name\"")
  (check-says (refused-by (lambda () (press! "C-c C-c"))) "puts in an identifier")
  (check-equal? #f (contains? (database-test/shop:said) "irritant"))
  (sql! "pg" "a.sql" "vacuum orders")
  (check-says (refused-by (lambda () (press! "C-c C-p"))) "VACUUM has no plan")
  (sql! "lite" "a.sql" "begin;\ninsert into blank values (1, 'x');")
  (press! "C-c C-b")
  (sql! "lite" "a.sql" "commit")
  (check-says (refused-by (lambda () (press! "C-c C-p"))) "COMMIT has no plan")
  (check-equal? 'open (database/editor:transaction (editor)))
  (press! "C-c C-t k"))

;;; What is kept

(test "rows are kept up to so many bytes, however large each is, and what is left out is said"
  (for-each
    (lambda (case)
      (options:set! database/runs:most-bytes 3000000)
      (run! (car case) "a.sql" (cadr case))
      (options:unset! database/runs:most-bytes)
      (check (<= 2 (length (rows 100)) 12))
      (check-equal? 60 (database/runs:entry-total (entry)))
      (check (<= 40000000 (database/runs:entry-left-out (entry))))
      (press! "C-c C-z M->")
      (check-says (car (texts "database-foot")) " of 60 rows. The others, " " MB, were read and not kept"))
    '(("pg" "select repeat('x', 1000000) as v from generate_series(1, 60)")
      ("lite" "with recursive n(i) as (select 1 union all select i + 1 from n where i < 60) select replace(hex(zeroblob(500000)), '0', 'x') as v from n"))))

(test "a value too long to show has its size beside it, as in a table"
  (run! "pg" "a.sql" "select repeat('x', 3000000) as v, repeat('y', 300) as w")
  (check-equal? '("2.9MB") (map (lambda (text) (list->string (filter (lambda (c) (not (memv c '(#\… #\space #\x202F #\xA0)))) (string->list text)))) (texts "database-word")) ))

(test "notices in their thousands are handed over in groups, and the first and the last are kept"
  (sql! "pg" "a.sql" "do $$ begin for i in 1..20000 loop raise notice 'line %', i; end loop; end $$")
  (let ([drawn 0])
    (advice-add! database/runs:changed (lambda (next . rest) (set! drawn (+ drawn 1)) (apply next rest)))
    (press! "C-c C-c")
    (check (< drawn 100)))
  (check-equal? '(400 19600) (list (length (database/runs:entry-notices (entry))) (database/runs:entry-missed (entry))))
  (check-says (car (runs)) "20,000 notices")
  (check-says (car (texts "database-notices")) "line 200" "19,600 notices left out" "line 19801" "line 20000"))

(test "a notice is kept to so many letters, however long the server makes it"
  (run! "pg" "a.sql" "do $$ begin raise notice '%', repeat('x', 100000) using detail = repeat('y', 100000); end $$")
  (let ([n (car (database/runs:entry-notices (entry)))])
    (check (<= (string-length (caddr n)) 4000))
    (check (<= (string-length (cadddr n)) 4000))))

;;; Where it is shown

(test "a run shows its results though the zoom hides their view, and takes the place of those of a buffer that is not shown"
  (run! "pg" "a.sql" "select 1")
  (press! "C-x 1")
  (check (layout:zoomed-view))
  (press! "C-c C-c")
  (check-equal? '(("1")) (rows 1))
  (check (memq (database-test/shop:results-view) (layout:views)))
  (press! "C-x 1 C-c C-p")
  (check (exists database/plan:in (layout:views)))
  (press! "q")
  (press! "C-c C-c")
  (let ([before (length (layout:views))] [b (buffers:make "b.sql" "select 2")])
    (views:set-buffer! (find (lambda (v) (eq? (views:buffer v) (buffers:find "a.sql"))) (layout:views)) b)
    (layout:select! (layout:find-view b))
    ((eval-in-module 'set-major-mode '(modes)) sql:mode b)
    (database/editor:tie! b '("pg" . #f))
    (views:set-point! (layout:selected-view) 3)
    (test-user:settle)
    (press! "C-c C-c")
    (check-equal? before (length (layout:views)))
    (check-equal? '(("2")) (rows 1))
    (buffers:kill! b)))

(test "a plan stands while the user is asked whether its statement may be run"
  (sql! "pg" "a.sql" "delete from blank")
  (press! "C-c C-p")
  (press! "m")
  (check-says (question) "Measuring runs “delete from blank”")
  (check-says (cadr (bars)) "Estimated, not run; waits for your answer")
  (check (not (contains? (cadr (bars)) "Stop")))
  (answer! "no")
  (check-says (cadr (bars)) "Estimated, not run")
  (check-not-says (cadr (bars)) "waits"))

(test "RET on any cell of a result opens its row, where one table's key is in it"
  (run! "pg" "a.sql" "select id, name from customers order by id")
  (press! "C-c C-z TAB RET")
  (check-equal? "pg:customers" (buffers:name (views:buffer (layout:selected-view))))
  (run! "pg" "a.sql" "select 1 as one")
  (press! "C-c C-z")
  (check-says (refused-by (lambda () (press! "RET"))) "leads nowhere"))

(test "production's question quotes the statement, names CASCADE, and asks before a program is run"
  (sql! "live" "a.sql" "") (toggle-writes!) (answer! "yes")
  (postgres "create table parent (id int primary key)" "create table child (id int references parent)")
  (for-each
    (lambda (case) (run! "live" "a.sql" (car case)) (check-says (question) (cadr case)) (answer! "no"))
    '(("drop table parent cascade" "Run “drop table parent cascade”, which changes it?")
      ("drop table if exists parent, a_table_with_a_long_name_1, a_table_with_a_long_name_2, a_table_with_a_long_name_3\n  cascade" "…”, with CASCADE, which changes it?")
      ("do $$ begin\n  delete from blank;\nend $$" "Run “do $$ begin delete from blank; end $$”, which changes it?")
      ("copy blank to program 'cat'" "Run “copy blank to program 'cat'”")))
  (toggle-writes!)
  (run! "live" "a.sql" "copy blank to program 'cat'")
  (check-says (message) "would run a program on the server"))

(test "keywords are completed as the user writes them"
  (for-each
    (lambda (case) (sql! "pg" "a.sql" (car case)) (press! "C-M-i") (check-equal? (cadr case) (sql:buffer-text (buffers:find "a.sql"))))
    '(("select id from orders ord⌁" "select id from orders order by") ("SELECT id FROM orders ORD⌁" "SELECT id FROM orders ORDER BY"))))

(test "a buffer with no connection has one to choose, and Run, for the mouse"
  (let ([b (buffers:make "untied.sql" "select 1")])
    (layout:reset-layout)
    ((eval-in-module 'set-major-mode '(modes)) sql:mode b)
    (layout:switch-to-buffer b)
    (test-user:settle)
    (check-says (car (bars)) "Choose a connection" "Run")
    (buffers:kill! b)))

(test "g on a plan that was measured, or on a WITH, that writes asks as for any other write"
  (postgres "insert into blank values (5, 'five')")
  (for-each
    (lambda (text asked)
      (run! "pg" "a.sql" text)
      (press! "C-c C-z")
      (press! "g")
      (check-equal? (list text asked) (list text (and (question) (contains? (question) "again?") #t)))
      (when asked (press! "C-g")))
    '("explain analyze update blank set why = 'x' where id = 5" "with gone as (delete from blank where id = 99 returning id) select * from gone"
      "explain analyze select * from blank" "select * from blank where id = 5 for update" "with found as (select 1) select * from found")
    '(#t #t #f #f #f))
  (clear!))
