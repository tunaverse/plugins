#!tuna
(import (tuna) (test) (database driver) (database catalogue) (database pages) (prefix (sql completion) sql:) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database shop" "create database other")
(define file (string-append (getenv "HOME") "/shop.db"))
(database-test/server:make-sqlite! file)

(define pg (database-test/server:open-postgres "shop" 'sql))
(define looker (database-test/server:open-postgres "shop" 'lookup))
(define lite (database-test/server:open-sqlite file 'sql))

(define (execute! link . statements) (for-each (lambda (s) (link-run link s)) statements))

(execute! pg "create schema audit" "create type status as enum ('open', 'a,b', 'c\"d', '')" "create domain positive as int check (value > 0)" "create type pair as (a int, b text)"
  "create table customers (id int primary key, name text not null, unique (name))" "comment on table customers is 'Who buys'"
  "create table orders (id int generated always as identity primary key, customer_id int references customers on delete cascade, status status not null default 'open', total numeric(10,2) check (total >= 0), many positive)"
  "comment on column orders.total is 'With tax'" "create index orders_total on orders (total desc) where total > 1"
  "create function touch() returns trigger language plpgsql as 'begin return new; end'" "create trigger touch before update on orders for each row execute function touch()"
  "create function tax(total numeric, rate int default 2) returns numeric language sql as 'select total'" "create function tax(total int) returns int language sql as 'select total'"
  "create procedure close_all() language sql as 'select 1'" "create view open_orders as select id, status from orders" "create materialized view totals as select sum(total) from orders"
  "create sequence audit.seq" "create table audit.\"Change Log\" (\"when\" timestamptz)"
  "create table events (id int, day date not null, primary key (id, day)) partition by range (day)" "create table events_2026 partition of events for values from ('2026-01-01') to ('2027-01-01')"
  "insert into customers select i, 'c' || i from generate_series(1, 50) i" "analyze customers")
(execute! lite "create table customers (id integer primary key, name text not null unique)"
  "create table orders (id integer primary key, customer_id integer references customers on delete cascade, total real check (total >= 0))"
  "create index orders_total on orders (total) where total > 1" "create trigger touch after update on orders begin select 1; end" "create view open_orders as select id from orders"
  "create table \"Change Log\" (\"when\" text primary key) without rowid" ) 

(define (named name items key) (find (lambda (o) (equal? name (key o))) items))

(test "a server's databases and a database's schemas are listed, the open one marked"
  (check-equal? '(("other" #f) ("postgres" #f) ("shop" #t)) (map (lambda (d) (list (database-info-name d) (database-info-current? d))) (read-databases looker)))
  (check-equal? '("audit" "public") (map schema-name (read-schemas looker)))
  (check-equal? '("main") (map schema-name (read-schemas lite)))
  (check-equal? (list file) (map database-info-name (read-databases lite))))

(test "a schema's objects are listed with their kinds, estimates and comments, a partition under its table"
  (let ([objects (read-objects looker "public")])
    (check-equal?
      '(("close_all" procedure) ("customers" table) ("events" partitioned-table) ("events_2026" table) ("open_orders" view) ("orders" table) ("orders_id_seq" sequence) ("pair" composite)
        ("positive" domain) ("status" enum) ("tax" function) ("tax" function) ("totals" materialized-view) ("touch" function))
      (map (lambda (o) (list (object-name o) (object-kind o))) objects))
    (check-equal? '(50 "Who buys") (let ([o (named "customers" objects object-name)]) (list (object-estimate o) (object-comment o))))
    (check-equal? #f (object-estimate (named "orders" objects object-name)))
    (check-equal? "events" (object-parent (named "events_2026" objects object-name)))
    (check-equal? '("total integer" "total numeric, rate integer")
      (list-sort string<? (map object-arguments (filter (lambda (o) (string=? "tax" (object-name o))) objects)))))
  (check-equal? '(("Change Log" table) ("seq" sequence)) (map (lambda (o) (list (object-name o) (object-kind o))) (read-objects looker "audit")))
  (check-equal? '(("audit" "Change Log") ("audit" "seq")) (map (lambda (o) (list (object-schema o) (object-name o))) (list-head (read-every-object looker) 2)))
  (check-equal? '(("Change Log" table) ("customers" table) ("open_orders" view) ("orders" table))
    (map (lambda (o) (list (object-name o) (object-kind o))) (read-objects lite "main")))
  (execute! lite "insert into customers values (1, 'a'), (2, 'b')" "analyze")
  (check-equal? 2 (object-estimate (named "customers" (read-every-object lite) object-name))))

(test "a table's columns come with type, default, comment and an enumeration's values"
  (let ([r (read-relation looker "public" "orders")])
    (define (f name) (relation-column r (relation-column-index r name)))
    (check-equal? '("integer" "integer" "status" "numeric(10,2)" "positive") (map field-type (vector->list (relation-columns r))))
    (check-equal? '("open" "a,b" "c\"d" "") (field-labels (f "status")))
    (check-equal? "'open'::status" (field-default (f "status")))
    (check-equal? "With tax" (field-comment (f "total")))
    (check-equal? '("customers" ("id") "cascade") (let ([k (car (relation-foreign-keys r))]) (list (foreign-key-other-table k) (foreign-key-other-columns k) (foreign-key-on-delete k))))
    (check-equal? '("orders") (map foreign-key-table (read-referrers looker "public" "customers")))))

(define (part name details) (cdr (assq name details)))

(test "everything about one table is read, each part by itself"
  (let ([d (read-details looker "public" "orders")])
    (check-equal? '(relation constraints referrers indexes triggers definition sizes) (map car d))
    (check-equal? '((primary-key "PRIMARY KEY (id)") (foreign-key "FOREIGN KEY (customer_id) REFERENCES customers(id) ON DELETE CASCADE") (check "CHECK ((total >= (0)::numeric))"))
      (map (lambda (k) (list (constraint-kind k) (constraint-definition k))) (filter (lambda (k) (not (eq? 'not-null (constraint-kind k)))) (part 'constraints d))))
    (check-equal? '((#t #t #f) (#f #f #t)) (map (lambda (i) (list (index-primary? i) (index-unique? i) (index-partial? i))) (part 'indexes d)))
    (check-equal? '("touch") (map trigger-name (part 'triggers d)))
    (check (sizes? (part 'sizes d)))
    (let ([sql (part 'definition d)])
      (check (string? sql))
      (execute! (database-test/server:open-postgres "other" 'sql)
        "create type status as enum ('open')" "create domain positive as int" "create table customers (id int primary key)"
        "create function touch() returns trigger language plpgsql as 'begin return new; end'")
      (database-test/server:psql "other" sql)))
  (check (string? (part 'definition (read-details looker "public" "open_orders"))))
  (check (string? (read-routine-definition looker (object-id (named "touch" (read-objects looker "public") object-name)))))
  (let ([d (read-details lite "main" "orders")])
    (check-equal? '(primary-key foreign-key) (map constraint-kind (part 'constraints d)))
    (check-equal? '(("orders_total" #t)) (map (lambda (i) (list (index-name i) (index-partial? i))) (part 'indexes d)))
    (check-equal? '("touch") (map trigger-name (part 'triggers d)))
    (check-equal? 4096 (sizes-table (part 'sizes d)))
    (check (string? (part 'definition d)))))

(test "a table locked by another holds up its own parts for two seconds, and nothing else"
  (let ([holder (database-test/server:open-postgres "shop" 'sql)] [start (current-time 'time-monotonic)])
    (execute! holder "begin" "alter table orders add column extra int")
    (let ([d (read-details looker "public" "orders")])
      (check-equal? '(locked locked #f locked #f locked locked)
        (map (lambda (p) (and (failure? (cdr p)) (failure-kind (cdr p)))) d)))
    (check-compare < (time-second (time-difference (current-time 'time-monotonic) start)) 6)
    (check-equal? 14 (length (read-objects looker "public")))
    (check (relation? (read-relation looker "public" "customers")))
    (execute! holder "rollback")
    (check (relation? (read-relation looker "public" "orders")))))

(test "a broken table of SQLite leaves the others listed and completed"
  (let ([broken (string-append (getenv "HOME") "/broken.db")])
    (database-test/server:make-sqlite! broken "create table good (id integer primary key, v text)" "create table gone (x)" "create view lost as select * from gone"
      "create table child (id integer primary key, good integer references good)" "drop table gone"
      "pragma writable_schema = on" "insert into sqlite_schema values ('table', 'strange', 'strange', 0, 'create virtual table strange using nomodule(x)')")
    (let ([link (database-test/server:open-sqlite broken 'lookup)])
      (check-equal? '("child" "good" "lost" "strange") (map object-name (read-objects link "main")))
      (check (relation? (read-relation link "main" "good")))
      (check-equal? '("child") (map foreign-key-table (read-referrers link "main" "good")))
      (check (failure? (cdr (assq 'relation (read-details link "main" "lost")))))
      (let ([completion (read-completion link)])
        (check-equal? '("main" "good" table (("id" "INTEGER") ("v" "TEXT"))) (find (lambda (r) (string=? "good" (cadr r))) (car completion)))
        (check (sql:catalogue? (apply sql:make-catalogue completion)))))))

(define (completed catalogue sql dialect) (let-values ([(start candidates) (sql:completions catalogue sql (string-length sql) dialect)]) (map sql:candidate-text candidates)))

(test "what completion needs is what (sql completion) takes"
  (let ([catalogue (apply sql:make-catalogue (read-completion looker))])
    (check (member "customer_id" (completed catalogue "select * from orders where cust" 'postgres)))
    (check (member "open_orders" (completed catalogue "select * from open" 'postgres))))
  (let ([catalogue (apply sql:make-catalogue (read-completion lite))])
    (check (member "customer_id" (completed catalogue "select * from orders where cust" 'sqlite)))))
