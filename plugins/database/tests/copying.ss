#!tuna
(import (tuna) (test) (test-runner) (test-user) (eval-test caught-reports) (buffers) (views) (layout) (kill-ring) (echo-area) (minibuffer) (files) (file-picker)
        (options) (database) (database table) (database grid) (database runs) (database-test server) (database-test shop))

(database-test/shop:make!)

(define %values
  '("create table mix (id int primary key, t text, n numeric(10,2), b boolean, y bytea, j jsonb, g int generated always as (id * 2) stored)"
    "insert into mix (id, t, n, b, y, j) values (1, null, null, null, null, null), (2, '', 1.50, true, '\\x00ff', '{\"a\": [1, null]}'),
       (3, E'a,b\\t\"c\"\\nd', -0.25, false, '\\x', '\"x\"'), (4, 'NULL', 10000000.00, true, '\\x41', '[]'), (5, '=1+1', 0, false, null, 'null'),
       (6, E'back\\\\slash | pipe\\r\\n', 'NaN', null, null, '1.5'), (7, repeat('long ', 1000), 2, true, decode(repeat('ab', 5000), 'hex'), '{}'),
       (8, '\\.', 3, true, null, null), (9, ' spaces ', 4, false, null, null)"))

(apply database-test/server:psql "shop" %values)

(define (psql . statements) (apply database-test/server:psql "shop" statements))
(define press! database-test/shop:press!)
(define said database-test/shop:said)
(define go! database-test/shop:go!)
(define (killed) (car (kill-ring:current)))
(define (contains? text part) (let ([n (string-length part)]) (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define folder (string-append (getenv "HOME") "/exports"))
(mkdir folder)

(define (contents path) (call-with-input-file path (lambda (p) (let ([text (get-string-all p)]) (if (eof-object? text) "" text)))))

(define (open! connection name)
  (database-test/shop:forget-tables!)
  (layout:reset-layout)
  (database-test/shop:open! connection name))

(define (export! key name)
  (press! (string-append "E " key))
  (let ([p (minibuffer:current-prompt)])
    (check p)
    (minibuffer:set-input! p (string-append folder "/" name)))
  (press! "RET")
  (test-runner:wait-until (lambda () (contains? (or (said) "") "Exported")) (lambda () (format "said ~s" (said))))
  (database-test/shop:rest!))

(define (columns-to-end) (press! "C-a C-SPC C-e"))

(test "an exported CSV file is byte for byte what psql's COPY writes of the same rows"
  (open! "pg" "mix")
  (export! "c" "mix.csv")
  (check-equal? (psql "\\copy (select * from mix order by id) to stdout with (format csv, header)") (contents (string-append folder "/mix.csv")))
  (check (contains? (said) "Exported 9 rows"))
  (check (contains? (said) "mix.csv")))

(test "an export never replaces a file, names the one it wrote, and leaves no partial file"
  (open! "pg" "mix")
  (call-with-output-file (string-append folder "/taken.csv") (lambda (p) (put-string p "mine")))
  (export! "c" "taken.csv")
  (check-equal? "mine" (contents (string-append folder "/taken.csv")))
  (check (contains? (said) "taken.csv was there already and was left alone"))
  (check (contains? (contents (string-append folder "/taken (2).csv")) "id,t,n,b,y,j,g"))
  (check-equal? '() (filter (lambda (name) (contains? name ".part")) (directory-list folder))))

(test "exported JSON holds what to_jsonb gives of the same rows"
  (open! "pg" "mix")
  (export! "j" "mix.json")
  (let ([json (contents (string-append folder "/mix.json"))])
    (call-with-output-file (string-append folder "/check.sql")
      (lambda (p)
        (put-string p (string-append "select $json$" json "$json$::jsonb = (select jsonb_agg(to_jsonb(m) order by id) from mix m);\n"))))
    (check-equal? "t\n" (database-test/server:psql "shop" (string-append "\\i " folder "/check.sql")))))

(test "exported INSERT statements replayed into the emptied table give the same rows"
  (open! "pg" "mix")
  (export! "i" "replay.sql")
  (psql "create table mix_before as select * from mix" "delete from mix")
  (database-test/server:psql "shop" (string-append "\\i " folder "/replay.sql"))
  (check-equal? "0\n" (psql "select count(*) from ((select * from mix except select * from mix_before) union all (select * from mix_before except select * from mix)) d"))
  (check-equal? "9\n" (psql "select count(*) from mix"))
  (psql "drop table mix_before"))

(test "an export takes the whole table as filtered and sorted, not the rows read"
  (open! "pg" "orders")
  (options:set! database/table:rows-at-a-time 10)
  (press! "g")
  (go! 0 "status")
  (press! "f =")
  (go! 0 "total")
  (press! "s s")
  (export! "c" "paid.csv")
  (options:unset! database/table:rows-at-a-time)
  (check-equal? (psql "\\copy (select * from orders where status = 'paid' order by total desc nulls last, id desc) to stdout with (format csv, header)")
    (contents (string-append folder "/paid.csv"))))

(for-each
  (lambda (connection)
    (test (string-append "W copies the cell, the region or the marked rows in each format, in " connection)
      (open! connection "orders")
      (go! 9 "note")
      (press! "W c")
      (check-equal? "Note 10\n" (killed))
      (press! "W t")
      (check-equal? "Note 10" (killed))
      (go! 0 "note")
      (press! "W c")
      (check-equal? "\n" (killed))
      (press! "W j")
      (check-equal? "[\n  {\"note\": null}\n]\n" (killed))
      (go! 9 "note")
      (press! "W m")
      (check-equal? "| note |\n| --- |\n| Note 10 |\n" (killed))
      (press! "W u")
      (check-equal? (if (string=? connection "pg") "UPDATE public.orders SET note = 'Note 10' WHERE id = 10;\n" "UPDATE orders SET note = 'Note 10' WHERE id = 10;\n") (killed))
      (go! 0 "id")
      (press! "m m W i")
      (check-equal? 2 (length (filter (lambda (c) (char=? c #\newline)) (string->list (killed)))))
      (check (contains? (killed) "INSERT INTO "))
      (check (contains? (said) "Copied 2 INSERT statements"))
      (press! "U")
      (go! 0 "id")
      (columns-to-end)
      (press! "W c")
      (check (contains? (said) "Copied 1 row of"))))
  '("pg" "lite"))

(test "UPDATE is refused for a key alone, and copying a cut value reads all of it"
  (open! "pg" "mix")
  (go! 0 "id")
  (check (contains? (database-test/shop:refused-by (lambda () (press! "W u"))) "would set nothing"))
  (go! 6 "t")
  (press! "W c")
  (check-equal? (string-append (apply string-append (map (lambda (i) "long ") (iota 1000))) "\n") (killed)))

(test "the menu says how each format writes NULL and empty, and that a CSV cell is not changed"
  (open! "pg" "orders")
  (press! "W")
  (let ([screen (test-user:element-text (test-user:screen))])
    (check (contains? screen "CSV: NULL as nothing, empty as \"\""))
    (check (contains? screen "a cell starting = is not changed")))
  (press! "C-g"))

(test "an INSERT from a result names the table its columns are all from, with their names there, and else table_name"
  (database-test/shop:forget-tables!)
  (database-test/shop:run-buffer! "pg" "copy.sql" "select id as number, name from customers where id < 3 order by id")
  (press! "C-c C-z")
  (test-runner:wait-until (lambda () (database-test/shop:results-view)))
  (database-test/shop:rest!)
  (press! "C-SPC C-e W i")
  (check-equal? "INSERT INTO public.customers (id, name) VALUES (1, 'Customer 1');\n" (killed))
  (database-test/shop:run-buffer! "pg" "copy.sql" "select c.id, o.total from customers c join orders o on o.customer_id = c.id where o.id = 1")
  (press! "C-c C-z C-SPC C-e W i")
  (check-equal? "INSERT INTO table_name (id, total) VALUES (2, 1.00);\n" (killed))
  (check (contains? (said) "Put the table’s name in place of table_name")))

(test "an export of a result that stopped at its limit runs the statement again, read-only, and takes every row"
  (database-test/shop:forget-tables!)
  (options:set! database/runs:most-rows 20)
  (database-test/shop:run-buffer! "pg" "big.sql" "select i, 'v' || i as v from generate_series(1, 500) i")
  (press! "C-c C-z")
  (database-test/shop:rest!)
  (export! "c" "big.csv")
  (options:unset! database/runs:most-rows)
  (check-equal? (psql "\\copy (select i, 'v' || i as v from generate_series(1, 500) i) to stdout with (format csv, header)") (contents (string-append folder "/big.csv")))
  (check (contains? (said) "Exported 500 rows")))

(test "an export of a result that holds every row writes the rows shown"
  (database-test/shop:forget-tables!)
  (database-test/shop:run-buffer! "lite" "small.sql" "select 1 as a, null as b, '' as c")
  (press! "C-c C-z")
  (database-test/shop:rest!)
  (export! "c" "small.csv")
  (check-equal? "a,b,c\n1,,\"\"\n" (contents (string-append folder "/small.csv"))))

(test "stopping an export leaves neither the file nor a partial one"
  (open! "pg" "orders")
  (let ([before (length (directory-list folder))])
    (database-test/shop:with-locked "orders"
      (lambda ()
        (press! "E c")
        (minibuffer:set-input! (minibuffer:current-prompt) (string-append folder "/locked.csv"))
        (test-user:press! "RET")
        (test-runner:wait-until (lambda () (database/table:waiting (database-test/shop:table))))
        (test-user:press! "C-c C-k")
        (database-test/shop:rest!)))
    (check-equal? before (length (directory-list folder)))
    (check (not (file-exists? (string-append folder "/locked.csv"))))))

(test "a copy says that waiting changes are in it, and writes no default and no required value as a value"
  (for-each
    (lambda (connection)
      (open! connection "orders")
      (go! 0 "total")
      (press! "e C-a C-k")
      (database-test/shop:type! "5")
      (press! "RET W c")
      (check (contains? (killed) "5"))
      (check (contains? (said) "Waiting changes are in it"))
      (press! "w")
      (check (contains? (said) "Waiting changes are in it"))
      (go! 0 "status")
      (press! "e C-c C-d")
      (let ([had (killed)])
        (for-each
          (lambda (keys)
            (check (contains? (database-test/shop:refused-by (lambda () (press! keys))) "default")))
          '("w" "W c" "W m" "W j"))
        (check-equal? had (killed)))
      (if (string=? connection "pg")
          (begin
            (press! "W u")
            (check-equal? "UPDATE public.orders SET status = DEFAULT WHERE id = 1;\n" (killed)))
          (check (contains? (database-test/shop:refused-by (lambda () (press! "W u"))) "SQLite")))
      (press! "+")
      (go! 0 "customer_id")
      (check (contains? (database-test/shop:refused-by (lambda () (press! "W c"))) "required"))
      (check (contains? (database-test/shop:refused-by (lambda () (press! "W i"))) "required"))
      (database-test/shop:forget-tables!))
    '("pg" "lite")))

(test "an export has a column added since the table was opened"
  (psql "create table grown (id int primary key)" "insert into grown values (1)")
  (open! "pg" "grown")
  (psql "alter table grown add note text default 'late'")
  (export! "c" "grown.csv")
  (check-equal? "id,note\n1,late\n" (contents (string-append folder "/grown.csv")))
  (psql "drop table grown"))

(test "killing the table's buffer stops its export, which leaves no file"
  (open! "pg" "orders")
  (let ([before (length (directory-list folder))] [b (database/grid:grid-buffer (database-test/shop:grid))])
    (database-test/shop:with-locked "orders"
      (lambda ()
        (press! "E c")
        (minibuffer:set-input! (minibuffer:current-prompt) (string-append folder "/killed.csv"))
        (test-user:press! "RET")
        (test-runner:wait-until (lambda () (database/table:waiting (database-test/shop:table))))
        (buffers:kill! b)
        (test-user:settle)))
    (database-test/shop:rest!)
    (test-runner:wait-until (lambda () (not (exists (lambda (name) (contains? name ".part")) (directory-list folder)))))
    (check-equal? before (length (directory-list folder)))
    (check (not (file-exists? (string-append folder "/killed.csv"))))))

