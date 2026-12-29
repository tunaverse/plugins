#!tuna
(import (tuna) (test) (sql completion))

(define shop
  (make-catalogue
    '(("public" "customers" table (("id" "integer") ("email" "text") ("prefs" "jsonb")))
      ("public" "orders" table (("id" "integer") ("customer_id" "integer") ("status" "order_status") ("note" "text")
                                ("placed_at" "timestamptz")))
      ("public" "order_items" table (("order_id" "integer") ("product_id" "integer") ("quantity" "integer")))
      ("public" "products" table (("id" "integer") ("sku" "text") ("title" "text") ("price" "numeric")))
      ("public" "paid_orders" view (("id" "integer")))
      ("audit" "Change Log" table (("when" "timestamptz") ("what" "text"))))
    '(("public" "order_total" "(order_id integer)") ("pg_catalog" "coalesce" #f) ("pg_catalog" "count" #f))
    '(("public" "order_status") ("pg_catalog" "integer") ("audit" "level"))
    '(("public" "orders" ("customer_id") "public" "customers" ("id"))
      ("public" "order_items" ("order_id") "public" "orders" ("id"))
      ("public" "order_items" ("product_id") "public" "products" ("id")))
    '("public" "pg_catalog")))

(define (at dialect catalogue marked)
  (let* ([i (let find ([i 0]) (if (char=? (string-ref marked i) #\⌁) i (find (+ i 1))))]
         [text (string-append (substring marked 0 i) (substring marked (+ i 1) (string-length marked)))])
    (let-values ([(start found) (completions catalogue text i dialect)])
      (values (substring text start i) found))))

(define (offered marked)
  (let-values ([(typed found) (at 'postgres shop marked)])
    found))

(define (texts kind found)
  (map candidate-text (filter (lambda (c) (eq? (candidate-kind c) kind)) found)))

(define (check-case dialect catalogue marked kind wanted unwanted)
  (let-values ([(typed found) (at dialect catalogue marked)])
    (let ([of-kind (texts kind found)] [all (map candidate-text found)])
      (check-equal? (list marked '() '())
        (list marked
          (filter (lambda (w) (not (member w of-kind))) wanted)
          (filter (lambda (w) (member w all)) unwanted))))))

(define (check marked kind wanted unwanted)
  (check-case 'postgres shop marked kind wanted unwanted))

(test "tables after FROM, and columns through an alias, a CTE or a subquery"
  (check "SELECT * FROM ⌁" 'table '("customers" "orders") '("email"))
  (check "SELECT * FROM ⌁" 'view '("paid_orders") '("email"))
  (check "SELECT c.⌁ FROM customers c;" 'column '("email" "prefs") '("sku"))
  (check "SELECT * FROM customers c WHERE c.⌁" 'column '("email") '("sku"))
  (check "SELECT * FROM products WHERE ⌁" 'column '("price" "sku") '("email"))
  (check "WITH recent AS (SELECT id, placed_at FROM orders)\nSELECT r.⌁ FROM recent r;" 'column '("id" "placed_at") '("note"))
  (check "SELECT * FROM orders o JOIN order_items i ON i.⌁" 'column '("quantity") '("note"))
  (check "SELECT s.⌁ FROM (SELECT sku, price AS cost FROM products) s;" 'column '("sku" "cost") '("title"))
  (check "SELECT s.⌁ FROM (SELECT * FROM products) AS s" 'column '("sku" "price") '("email"))
  (check "WITH a(x, y) AS (SELECT 1, 2), b AS (SELECT a.*, x AS z FROM a)\nSELECT b.⌁ FROM b" 'column '("x" "y" "z") '("id"))
  (check "WITH t AS (SELECT ⌁ FROM products) SELECT 1" 'column '("sku") '("email"))
  (check "SELECT * FROM audit.⌁" 'table '("\"Change Log\"") '("customers"))
  (check "SELECT * FROM public.⌁" 'table '("customers") '("\"Change Log\""))
  (check "SELECT \"Change Log\".⌁ FROM audit.\"Change Log\"" 'column '("\"when\"" "what") '())
  (check "SELECT \"A B\".⌁ FROM customers AS \"A B\"" 'column '("email") '())
  (check "SELECT audit.\"Change Log\".⌁ FROM audit.\"Change Log\"" 'column '("what") '()))

(test "subqueries see outer aliases, their own tables first, and each arm of a UNION is a scope"
  (check "SELECT * FROM customers c WHERE EXISTS (SELECT 1 FROM orders o WHERE o.customer_id = c.⌁" 'column '("email") '("sku"))
  (check "SELECT * FROM customers WHERE id IN (SELECT ⌁ FROM orders)" 'column '("customer_id" "status" "email") '("sku"))
  (check "SELECT coalesce(o.note, o.⌁) FROM orders o" 'column '("status") '("sku"))
  (check "SELECT * FROM orders o WHERE (o.id > 1 AND o.⌁" 'column '("status") '())
  (check "SELECT sku FROM products UNION SELECT ⌁ FROM customers" 'column '("email") '("sku"))
  (check "SELECT ⌁ FROM products p, customers c WHERE 1" 'column '("sku" "email") '("note"))
  (check "SELECT * FROM orders o JOIN LATERAL (SELECT * FROM order_items i WHERE i.order_id = o.⌁) x ON true"
    'column '("customer_id") '("sku"))
  (check "SELECT 1;\n\nSELECT c.⌁ FROM customers c;\n" 'column '("email") '("sku"))
  (check "SELECT * FROM orders WHERE\n\nSELECT c.⌁ FROM customers c;\n" 'column '("email") '()))

(test "a place for a table's name is where a clause or a command takes one"
  (check "DROP TABLE IF EXISTS ⌁" 'table '("orders") '("note"))
  (check "DROP VIEW ⌁" 'view '("paid_orders") '("note"))
  (check "COPY ⌁" 'table '("orders") '("note"))
  (check "SELECT * FROM orders WHERE EXISTS ⌁" 'column '("note") '("customers"))
  (check "SELECT view ⌁ FROM orders" 'column '("note") '("customers"))
  (check "CREATE TRIGGER g BEFORE INSERT ON ⌁" 'table '("orders") '()))

(define (names-at marked)
  (map candidate-text (filter (lambda (c) (not (memq (candidate-kind c) '(keyword function)))) (offered marked))))

(test "FROM inside a function's parentheses or after DISTINCT takes a column, not a table"
  (check "SELECT extract(epoch FROM ⌁) FROM orders" 'column '("placed_at") '("customers"))
  (check "SELECT substring(note FROM ⌁) FROM orders" 'column '("note") '("customers"))
  (check "SELECT trim(both 'x' FROM o.⌁) FROM orders o" 'column '("note") '("customers"))
  (check "SELECT * FROM orders WHERE note IS DISTINCT FROM ⌁" 'column '("note") '("customers"))
  (check "SELECT * FROM (orders o JOIN ⌁" 'table '("customers") '())
  (check "SELECT * FROM orders WHERE id IN (SELECT id FROM ⌁)" 'table '("customers") '("note")))

(test "nothing is offered where a new table's or column's name goes"
  (for-each (lambda (marked) (check-equal? (list marked '()) (list marked (names-at marked))))
    '("CREATE TABLE ⌁" "CREATE TABLE IF NOT EXISTS ⌁" "CREATE TABLE x (⌁" "CREATE TABLE x (id int, ⌁"
      "ALTER TABLE orders ADD COLUMN ⌁" "ALTER TABLE orders ADD ⌁" "ALTER TABLE orders ADD COLUMN IF NOT EXISTS ⌁"
      "ALTER TABLE orders ADD a int, ADD ⌁" "ALTER TABLE orders RENAME COLUMN note TO ⌁"
      "ALTER TABLE orders RENAME TO ⌁"))
  (check "ALTER TABLE orders ADD a int, DROP COLUMN ⌁" 'column '("note") '())
  (check "ALTER TABLE orders ADD FOREIGN KEY (⌁" 'column '("customer_id") '())
  (check "CREATE TABLE x (a int REFERENCES ⌁" 'table '("orders") '()))

(test "inside a constraint's parentheses in ALTER TABLE or CREATE TABLE an expression goes, not a clause"
  (check "ALTER TABLE orders ADD CHECK (⌁" 'column '("status") '("customers"))
  (check "ALTER TABLE orders ADD CONSTRAINT c CHECK (id > 0 AND ⌁" 'column '("status") '("customers"))
  (check "CREATE TABLE x (a int, CHECK (⌁" 'function '("coalesce") '()))

(test "a cast column keeps its alias, or without one its own name"
  (check "SELECT s.⌁ FROM (SELECT price::int AS cost FROM products) s" 'column '("cost") '("price"))
  (check "SELECT s.⌁ FROM (SELECT price::varchar(10) cost, sku::text::int FROM products) s" 'column '("cost" "sku") '("price"))
  (check "SELECT s.⌁ FROM (SELECT price::double precision, title::character varying FROM products) s"
    'column '("price" "title") '("precision" "varying")))

(test "a long chain of WITH queries completes at once, each query's columns read once"
  (let* ([columns "id, customer_id, status, note, placed_at, id, customer_id, status"]
         [text (apply string-append "WITH q0 AS (SELECT " columns " FROM orders)"
                 (map (lambda (i) (format ", q~a AS (SELECT ~a FROM q~a)" (+ i 1) columns i)) (iota 12)))])
    (check (string-append text " SELECT ⌁ FROM q12") 'column '("status") '("sku"))
    (check (string-append text " SELECT * FROM (SELECT * FROM q12) a WHERE a.⌁") 'column '("status") '("sku"))))

(test "columns after SET, in an INSERT's list, after RETURNING and in DELETE ... USING"
  (check "UPDATE orders SET ⌁" 'column '("status" "note") '("email"))
  (check "UPDATE orders SET note = 'x', ⌁" 'column '("status") '("email"))
  (check "UPDATE orders SET note = 'x' RETURNING ⌁" 'column '("status") '("email"))
  (check "INSERT INTO products (⌁" 'column '("sku" "price") '("email"))
  (check "INSERT INTO products (id, ⌁" 'column '("sku") '("email"))
  (check "INSERT INTO products (id) SELECT ⌁ FROM orders" 'column '("status") '())
  (check "DELETE FROM orders o USING customers c WHERE c.⌁" 'column '("email") '("sku"))
  (check "MERGE INTO products p USING products q ON p.id = q.⌁" 'column '("sku") '("email")))

(test "ALTER TABLE ... COLUMN, CREATE INDEX (, REFERENCES ( and ON CONFLICT offer the table's columns"
  (check "ALTER TABLE orders DROP COLUMN ⌁" 'column '("note" "status") '("sku"))
  (check "ALTER TABLE orders ALTER COLUMN ⌁" 'column '("note") '("sku"))
  (check "ALTER TABLE orders RENAME ⌁" 'column '("note") '("sku"))
  (check "ALTER TABLE IF EXISTS public.orders DROP COLUMN IF EXISTS ⌁" 'column '("note") '())
  (check "ALTER TABLE ⌁" 'table '("orders") '("note"))
  (check "CREATE INDEX ON orders (⌁" 'column '("status" "placed_at") '("sku"))
  (check "CREATE UNIQUE INDEX i ON orders USING btree (id, ⌁" 'column '("status") '("sku"))
  (check "CREATE INDEX ON ⌁" 'table '("orders") '("status"))
  (check "CREATE TABLE t (a int REFERENCES orders (⌁" 'column '("id") '("sku"))
  (check "INSERT INTO products (id) VALUES (1) ON CONFLICT (⌁" 'column '("sku") '("email"))
  (check "INSERT INTO products (id) VALUES (1) ON CONFLICT (id) DO UPDATE SET title = excluded.⌁" 'column '("sku" "title") '("email"))
  (check "INSERT INTO products (id) VALUES (1) ON CONFLICT (id) DO UPDATE SET ⌁" 'column '("title") '("email")))

(test "types follow :: and CAST ( ... AS"
  (check "SELECT '1'::⌁" 'type '("order_status" "integer" "audit.level") '("orders"))
  (check "SELECT CAST(note AS ⌁) FROM orders" 'type '("integer") '("note"))
  (check "SELECT x::in⌁ FROM t" 'type '("integer") '()))

(test "a function's alias names its column, or the alias lists them"
  (check "SELECT g.⌁ FROM generate_series(1, 3) AS g(n)" 'column '("n") '("g"))
  (check "SELECT g.⌁ FROM generate_series(1, 3) g" 'column '("g") '("n"))
  (check "SELECT v.⌁ FROM (VALUES (1, 2)) AS v(a, b)" 'column '("a" "b") '()))

(test "after ON, the join conditions the foreign keys give come first, the joined table's column first"
  (check-equal? '("o.customer_id = c.id") (texts 'join (offered "SELECT * FROM customers c JOIN orders o ON ⌁")))
  (check-equal? '("c.id = o.customer_id") (texts 'join (offered "SELECT * FROM orders o JOIN customers c ON ⌁")))
  (check-equal? '("i.order_id = o.id")
    (texts 'join (offered "SELECT * FROM orders o JOIN order_items i ON i.quantity > 1 AND ⌁")))
  (check-equal? '("products.id = order_items.product_id")
    (texts 'join (offered "SELECT * FROM order_items JOIN products ON ⌁")))
  (check-equal? "o.customer_id = c.id" (candidate-text (car (offered "SELECT * FROM customers c LEFT JOIN orders o ON ⌁"))))
  (check-equal? '() (texts 'join (offered "SELECT * FROM customers c JOIN products p ON ⌁"))))

(test "functions, keywords and notes"
  (check "SELECT order_t⌁" 'function '("order_total") '())
  (check "SELECT ⌁ FROM orders" 'function '("order_total" "coalesce") '())
  (check "⌁" 'keyword '("SELECT") '("orders"))
  (check "SELECT 1; ⌁" 'keyword '("SELECT") '("orders"))
  (check "SELECT * FROM orders ⌁" 'keyword '("WHERE" "JOIN") '("status"))
  (check-equal? "order_status · orders"
    (candidate-note (find (lambda (c) (equal? (candidate-text c) "status")) (offered "SELECT ⌁ FROM orders")))))

(test "nothing in strings, comments, dollar-quoted bodies or psql's commands"
  (for-each (lambda (marked) (check-equal? (list marked '()) (list marked (offered marked))))
    '("SELECT * FROM orders WHERE note = 'c.⌁'" "SELECT * FROM orders WHERE status = '⌁" "SELECT 1 -- FROM ⌁"
      "SELECT /* FROM ⌁ */ 1" "DO $$ BEGIN UPDATE orders SET ⌁ END $$" "\\d ⌁" "-- FROM ⌁\nSELECT 1"
      "SELECT 1; -- ⌁")))

(define (typed marked)
  (let-values ([(typed found) (at 'postgres shop marked)])
    typed))

(test "candidates replace the word being typed, an open quote included, and keep the quotes of a closed pair"
  (check-equal? "ema" (typed "SELECT c.ema⌁ FROM customers c"))
  (check-equal? "" (typed "SELECT c.⌁ FROM customers c"))
  (check-equal? "\"Ch" (typed "SELECT * FROM audit.\"Ch⌁"))
  (check "SELECT * FROM audit.\"Ch⌁" 'table '("\"Change Log\"") '())
  (check-equal? "Ch" (typed "SELECT * FROM audit.\"Ch⌁\""))
  (check "SELECT * FROM audit.\"Ch⌁\"" 'table '("Change Log") '("\"Change Log\"")))

(define lite
  (make-catalogue
    '(("main" "Customers" table (("Id" "INTEGER") ("email" "TEXT")))
      ("main" "orders" table (("id" "INTEGER") ("customer_id" "INTEGER") ("order" "INTEGER"))))
    '() '() '(("main" "orders" ("customer_id") "main" "Customers" ("Id")))
    '("main" "temp")))

(test "SQLite compares names without case and quotes reserved ones"
  (check-case 'sqlite lite "SELECT c.⌁ FROM customers c" 'column '("Id" "email") '("customer_id"))
  (check-case 'sqlite lite "SELECT ⌁ FROM ORDERS" 'column '("\"order\"") '("email"))
  (check-case 'sqlite lite "SELECT * FROM customers AS C JOIN orders o ON ⌁" 'join '("o.customer_id = C.Id") '())
  (check-case 'sqlite lite "SELECT CAST(id AS ⌁) FROM orders" 'type '("INTEGER" "TEXT") '()))

(test "SQLite's keywords that are no names unquoted are quoted"
  (let* ([words '("add" "alter" "autoincrement" "between" "commit" "delete" "drop" "escape" "exists" "index" "insert"
                  "nothing" "raise" "set" "transaction" "update" "values")]
         [catalogue (make-catalogue (list (list "main" "t" 'table (map (lambda (w) (list w #f)) words))) '() '() '() '("main"))])
    (check-case 'sqlite catalogue "SELECT ⌁ FROM t" 'column (map (lambda (w) (string-append "\"" w "\"")) words) words)))

(test "PostgreSQL folds unquoted names to lower case, and quoted ones it compares as written"
  (check "SELECT C.⌁ FROM CUSTOMERS c" 'column '("email") '())
  (check "SELECT * FROM \"Customers\" WHERE ⌁" 'keyword '() '("email")))

(test "make-catalogue checks the shape of its data"
  (check-raises assertion-violation? (make-catalogue '(("public" "t" table ("id"))) '() '() '() '())))

(define (object marked)
  (let* ([i (let find ([i 0]) (if (char=? (string-ref marked i) #\⌁) i (find (+ i 1))))] [text (string-append (substring marked 0 i) (substring marked (+ i 1) (string-length marked)))])
    (let-values ([(c start end) (object-at shop text i 'postgres)]) (and c (list (candidate-kind c) (candidate-object c) (substring text start end))))))

(test "the name at point is what completing it would have offered"
  (check-equal? '(column ("public" "orders" "status") "status") (object "select o.sta⌁tus from orders o"))
  (check-equal? '(table ("public" "orders") "orders") (object "select o.status from ord⌁ers o where true"))
  (check-equal? '(alias ("public" "orders") "o") (object "select o⌁.status from orders o"))
  (check-equal? '(column ("public" "customers" "email") "email") (object "select 1 from orders o join customers c on c.id = o.customer_id where email⌁ = 'a'"))
  (check-equal? '(table ("audit" "Change Log") "\"Change Log\"") (object "select * from audit.\"Change⌁ Log\""))
  (check-equal? '(function ("public" "order_total") "order_total") (object "select order_total⌁(1)"))
  (check-equal? '(view ("public" "paid_orders") "PAID_orders") (object "select * from ⌁PAID_orders"))
  (check-equal? #f (object "select nothing⌁ from orders"))
  (check-equal? #f (object "select 'orders⌁'"))
  (check-equal? '("customers.id" #f) (list (column-reference shop "public" "orders" "customer_id") (column-reference shop "public" "orders" "id"))))

(test "a result's columns are traced to the tables they are taken from"
  (define (origins text) (query-origins shop text 'sqlite))
  (check-equal? '(("public" "orders" "id") ("public" "customers" "email") #f ("public" "orders" "note"))
    (origins "select o.id, c.email as mail, o.id + 1, note n from orders o join customers c on c.id = o.customer_id where o.id > 1;"))
  (check-equal? '(("public" "products" "id") ("public" "products" "sku") ("public" "products" "title") ("public" "products" "price")) (origins "select * from products"))
  (check-equal? '(("public" "customers" "id") ("public" "customers" "email") ("public" "customers" "prefs") #f) (origins "select c.*, count(*) over () from customers c, orders"))
  ;; Which table's it is cannot be told.
  (check-equal? '(#f) (origins "select id from orders, customers"))
  (check-equal? '(#f) (origins "with x as (select id from orders) select id from x"))
  (check-equal? '(#f #f #f #f) (map origins '("select distinct id from orders" "select id from orders group by id" "select id from orders union select id from customers" "delete from orders"))))
