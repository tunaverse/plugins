#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (options) (kill-ring) (diagnostics) (echo-area) (sql)
        (database) (database definitions) (database connections) (database session) (database table) (database grid) (database going) (database editor) (database runs) (database results) (database-test server) (database-test shop))

(database-test/shop:make!)

(define press! database-test/shop:press!)
(define type! database-test/shop:type!)
(define sql! database-test/shop:sql!)
(define run! database-test/shop:run-buffer!)
(define runs database-test/shop:runs)
(define message database-test/shop:message)
(define rows database-test/shop:result-rows)
(define (editor) (let ([v (database-test/shop:view)]) (or (database/editor:in v) (database/results:editor (database/results:in v)))))
(define (on-both proc) (for-each proc '("pg" "lite")))
(define (postgres . statements) (apply database-test/server:psql "shop" statements))

(define (contains? text part)
  (let ([n (string-length part)]) (and text (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1))))))))
(define (check-says text . parts) (check-equal? (list text '()) (list text (filter (lambda (part) (not (contains? text part))) parts))))

(test "C-c C-c runs the statement at point, whole and alone, from anywhere in it and right after its end"
  (on-both
    (lambda (c)
      (for-each
        (lambda (text)
          (sql! c "a.sql" text)
          (press! "C-c C-c")
          (check-equal? '(("2" "a;b")) (rows 5))
          (check-equal? 1 (length (runs))))
        '("select 1, 'no';\nselect 2 as id,\n\n -- a ; in a comment\n 'a;b⌁' as x;\nselect 3" "select 1;\n\nselect 2, 'a;b';⌁\n\nselect 3;" "select 1;\n\nselect 2, 'a;b'⌁" "select 1;\n\n⌁-- about it\nselect 2, 'a;b';")))))

(test "the statement's columns have their names and types, two of one name told apart"
  (run! "pg" "a.sql" "select id, total, status, id, note, 1 + 1, now() from orders where id < 3")
  (check-equal? '(("id" "bigint") ("total" "numeric(10,2)") ("status" "order_status") ("id (2)" "bigint") ("note" "text") ("?column?" "integer") ("now" "timestamp with time zone"))
    (database-test/shop:result-columns))
  (run! "lite" "a.sql" "select id, total, note, 1.5 as x from orders where id < 12")
  (check-equal? '(("id" "INTEGER") ("total" "INTEGER") ("note" "TEXT") ("x" "REAL")) (database-test/shop:result-columns)))

(test "a buffer is run up to the statement that fails, which is marked and where M-g n goes"
  (on-both
    (lambda (c)
      (let ([b (run! c "a.sql" "select 1 as one;\n\nselect id,\n  nmae from customers;\n\nselect 2;")])
        (check-equal? '("select1 row" "select customersfailed" "selectnot run") (runs))
        (check-says (message) "nmae" "Line 4, column 3" "Nothing was changed")
        (let ([found (diagnostics:in b)])
          (check-equal? 1 (length found))
          (check-equal? "nmae" (document:text (buffers:document b) (diagnostics:diagnostic-start (car found)) (diagnostics:diagnostic-end (car found)))))
        (check-equal? b (views:buffer (database-test/shop:view)))
        (press! "M-g n")
        (check-equal? (diagnostics:diagnostic-start (car (diagnostics:in b))) (views:point (database-test/shop:view)))
        ;; The next run begins without it.
        (press! "M-<")
        (press! "C-c C-c")
        (check-equal? '() (diagnostics:in b))
        (check-equal? '("select1 row") (runs))))))

(test "the place of an error counts letters, after a comment, a parameter and others than English"
  (define (wrong b) (let ([d (car (diagnostics:in b))]) (document:text (buffers:document b) (diagnostics:diagnostic-start d) (diagnostics:diagnostic-end d))))
  (on-both (lambda (c) (check-equal? "x.nmae" (wrong (run! c "a.sql" "-- 日本語 🐟\nselect '🐟é', x.nmae from customers x")))))
  (let ([b (sql! "pg" "a.sql" "select :a::int, :b::int, nmae from customers")])
    (press! "C-c C-c")
    (check-equal? "nmae" (wrong b))))

(test "an error with no place marks the statement, and one inside a function says so"
  (postgres "create function bad() returns int language plpgsql as 'begin return 1 / 0; end'")
  (let ([b (run! "pg" "a.sql" "select bad()")])
    (check-says (message) "division by zero" "inside a function" "PL/pgSQL function bad() line 1 at RETURN" "SQLSTATE 22012")
    (check-equal? '(1 7) (let ([d (car (diagnostics:in b))]) (list (diagnostics:diagnostic-start d) (diagnostics:diagnostic-end d))))))

(test "psql's commands and COPY's data are refused by their line, and nothing is run"
  (define (refusal text) (sql! "pg" "a.sql" text) (database-test/shop:refused-by (lambda () (press! "C-c C-b"))))
  (check-says (refusal "drop table orders;\n\\c other\nselect 1") "Line 2 is a command of psql")
  (check-says (refusal "drop table orders;\n\ncopy blank from stdin;\n1\tx\n\\.\n") "Line 3 is a COPY")
  (sql! "lite" "a.sql" "drop table orders;\n.mode csv\n")
  (check-says (database-test/shop:refused-by (lambda () (press! "C-c C-b"))) "Line 2 is a command of the sqlite3 shell")
  (check-equal? "500" (substring (postgres "select count(*) from orders") 0 3)))

(test "the region's statements are run and no other"
  (sql! "pg" "a.sql" "select 1;\nselect 2;\nselect 3;")
  (press! "C-SPC C-n C-n C-c C-c")
  (check-equal? 2 (length (runs)))
  (check-equal? '(("2")) (rows 2)))

(test "a statement that writes says how many rows, and that it is committed; tables shown say they are older"
  (on-both
    (lambda (c)
      (database-test/shop:open! c "customers")
      (run! c "a.sql" "update customers set name = name where id < 4;\ninsert into blank values (7, 'x');\ndelete from blank where id = 99;\ncreate table made (a int);\ndrop table made")
      (check-equal? '("update customers3 rows, committed" "insert blank1 row, committed" "delete blank0 rows" "create table madecommitted" "drop table madecommitted") (runs))
      (layout:switch-to-buffer (buffers:find (string-append c ":customers")))
      (test-user:settle)
      (check-says (database-test/shop:bar) "read before your update at")
      (press! "g")
      (check (not (contains? (database-test/shop:bar) "read before")))
      (run! c "a.sql" "delete from blank;\nselect 1")
      (check-equal? #f (contains? (car (reverse (runs))) "committed")))))

(test "a transaction stands in both bars until it ends, and what it wrote is said to be open, committed or undone"
  (on-both
    (lambda (c)
      (sql! c "a.sql" "begin;\n\nupdate customers set name = 'Changed' where id = 1;\n\nselect name from customers where id = 1;\n\ncommit;")
      (press! "C-c C-c")
      (check-says (car (database-test/shop:bars)) "In transaction, 0 statements" "Commit" "Roll back")
      (check-says (cadr (database-test/shop:bars)) "In transaction")
      (press! "C-n C-n C-c C-c")
      (check-equal? '("begin" "update customers1 row, not committed") (runs))
      (check-says (message) "1 row updated, not committed yet" "locked until you commit or roll back")
      (press! "C-n C-n C-c C-c")
      (check-equal? '(("Changed")) (rows 1))
      (check-says (car (database-test/shop:bars)) "In transaction, 2 statements")
      (press! "C-c C-t k")
      (check-equal? '("begin" "update customersundone" "select customers1 row" "rollback") (runs))
      (check (not (contains? (car (database-test/shop:bars)) "transaction")))
      (check-equal? #f (database/editor:transaction (editor)))
      (press! "C-c C-t b")
      (press! "M-< C-n C-n C-c C-c C-c C-t c")
      (check-equal? '("begin" "update customers1 row, committed" "commit") (runs))
      (check-says (message) "Committed")
      (run! c "a.sql" "select name from customers where id = 1;\nupdate customers set name = 'Customer 1' where id = 1")
      (check-equal? #f (database/editor:transaction (editor))))))

(test "a failed statement leaves PostgreSQL's transaction to be mended: undone alone, or rolled back"
  (run! "pg" "a.sql" "begin;\nupdate customers set name = 'Kept' where id = 2;\ninsert into customers (id, nmae) values (99, 'x');")
  (check-equal? '("begin" "update customers1 row, not committed" "insert customersfailed") (runs))
  (check-says (car (database-test/shop:bars)) "Transaction failed" "Roll back")
  (check-says (message) "The server takes nothing more in this transaction" "Undo this statement only" "Roll back all")
  (press! "C-c C-t z")
  (check-equal? 'open (database/editor:transaction (editor)))
  (check-says (car (database-test/shop:bars)) "In transaction, 1 statement")
  (check-equal? "insert customersfailed, undone" (car (reverse (runs))))
  (press! "C-c C-t c")
  (check-equal? "Kept" (substring (postgres "select name from customers where id = 2") 0 4))
  (run! "pg" "a.sql" "begin;\nupdate customers set name = 'Lost' where id = 2;\nselect nothing;")
  ;; Asked of a failed transaction, a statement fails again and says so.
  (press! "C-c C-t k")
  (check-equal? #f (database/editor:transaction (editor)))
  (check-equal? "Kept" (substring (postgres "select name from customers where id = 2") 0 4)))

(test "a statement that did what was wanted can be undone alone too, and savepoints gone back to"
  (on-both
    (lambda (c)
      (run! c "a.sql" "begin;\ninsert into blank values (21, 'one');\nsavepoint mine;\ninsert into blank values (22, 'two');\ninsert into blank values (23, 'three');")
      (press! "C-c C-t z")
      (check-equal? '("begin" "insert blank1 row, not committed" "savepoint mine" "insert blank1 row, not committed" "insert blankundone") (runs))
      (press! "C-c C-t r")
      (check-equal? '("begin" "insert blank1 row, not committed" "savepoint mine" "insert blankundone" "insert blankundone" "rollback to mine") (runs))
      (press! "C-c C-t c")
      (run! c "a.sql" "select id from blank where id > 20;\ndelete from blank where id > 20")
      (check-equal? '(("21")) (rows 9)))))

(test "SET TRANSACTION can follow BEGIN, and a transaction can go on after AND CHAIN"
  (run! "pg" "a.sql" "begin;\nset transaction isolation level serializable;\ninsert into blank values (31, 'x');\ncommit and chain;\nselect current_setting('transaction_isolation');\nrollback;\ndelete from blank;")
  (check-equal? '("begin" "set transaction" "insert blank1 row, committed" "commit" "select1 row" "rollback" "delete blank1 row, committed") (map (lambda (text) (if (contains? text "set transaction") "set transaction" text)) (runs))))

(test "COMMIT of a failed transaction is said to have rolled it back"
  (run! "pg" "a.sql" "begin;\ninsert into blank values (41, 'x');\nselect nothing;")
  (press! "C-c C-t C-g")
  (sql! "pg" "a.sql" "commit")
  (press! "C-c C-c")
  (check-says (message) "Rolled back" "had failed")
  (check-equal? #t (and (member "insert blankundone" (runs)) #t)))

(test "notices stand with the statement they came from"
  (run! "pg" "a.sql" "do $$begin raise notice 'first'; raise warning 'second' using hint = 'look'; end$$;\nselect 1;\ncreate table if not exists orders (a int)")
  (check-equal? '("do2 notices" "select1 row" "create table orderscommitted, 1 notice") (map (lambda (text) (if (contains? text "do") "do2 notices" text)) (runs)))
  (press! "C-c C-z M-p")
  (check-says (car (database-test/shop:texts "database-notices")) "notice" "first" "warning" "second" "Hint: look")
  (press! "W")
  (check-equal? "first\nsecond" (car (kill-ring:current))))

(test "a result is bounded, says what it left out, and a statement that writes is run to its end all the same"
  (let ()
    (options:set! database/runs:most-rows 300)
    (on-both
      (lambda (c)
        (run! c "a.sql" "with recursive n(i) as (select 1 union all select i + 1 from n where i < 5000) select i from n")
        (check-equal? 300 (length (rows 5000)))
        (press! "C-c C-z M->")
        (check-says (car (database-test/shop:texts "database-foot")) "first 300 of 5,000 rows")
        (check-says (car (runs)) "first 300 rows")))
    (options:unset! database/runs:most-rows)
    (postgres "create table many (id int)")
    (run! "pg" "a.sql" "insert into many select generate_series(1, 5000) returning id")
    (check-equal? '("insert many5,000 rows, committed") (runs))
    (check-equal? "5000" (substring (postgres "select count(*) from many") 0 4))))

(test "a row that names its table's key leads there and back"
  (on-both
    (lambda (c)
      (run! c "a.sql" "select o.note, o.id as number, c.name from orders o join customers c on c.id = o.customer_id where o.id in (150, 160) order by o.id")
      (press! "C-c C-z n")
      (check-says (database-test/shop:refused-by (lambda () (press! "M-."))) "note")
      (press! "TAB M-.")
      (check-equal? (list (string-append c ":orders") '("id" "160")) (list (buffers:name (views:buffer (database-test/shop:view))) (database-test/shop:cell)))
      (press! "M-,")
      (check-equal? '("number" "160") (database-test/shop:cell)))))

(test "NULL, an empty string and a value with a tab or a line break look different and are copied as they are"
  (on-both
    (lambda (c)
      (run! c "a.sql" "select v from odd where id < 4 order by id")
      (check-equal? '("NULL" "empty") (list-head (database-test/shop:texts "database-word") 2))
      (press! "C-c C-z n n w")
      (check-equal? "  a\tb\n " (car (kill-ring:current))))))

(test "g runs a statement again, asking where it wrote"
  (run! "pg" "a.sql" "insert into blank values (51, 'x')")
  (press! "C-c C-z g")
  (check-says (car (database-test/shop:texts "minibuffer-question")) "Run “insert blank” again?")
  (type! "no") (press! "RET")
  (check-equal? 1 (length (runs)))
  (postgres "delete from blank")
  (press! "g") (type! "yes") (press! "RET")
  (check-equal? '("insert blank1 row, committed") (runs))
  (postgres "delete from blank"))

(test "a result kept stays as the next statement opens another"
  (run! "pg" "a.sql" "select 1 as kept")
  (press! "C-c C-z l")
  (let ([kept (views:buffer (database-test/shop:view))])
    (run! "pg" "a.sql" "select 2 as other")
    (check (buffers:live? kept))
    (check-equal? '(("2")) (rows 1))
    (layout:switch-to-buffer kept)
    (test-user:settle)
    (check-equal? '(("1")) (rows 1))
    ;; It outlives the SQL it is of.
    (buffers:kill! (buffers:find "a.sql"))
    (test-user:settle)
    (check-says (database-test/shop:bar) "Results" "a.sql")
    (check-equal? '(("1")) (rows 1))
    (press! "w")))
