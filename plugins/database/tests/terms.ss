#!tuna
(import (tuna) (test) (database driver) (database statement) (database catalogue) (database rows) (database terms) (database pages) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database terms")
(define file (string-append (getenv "HOME") "/terms.db"))
(database-test/server:make-sqlite! file)

(define pg (database-test/server:open-postgres "terms" 'sql))
(define lite (database-test/server:open-sqlite file 'sql))

(define (execute! link . statements) (for-each (lambda (s) (link-run link s)) statements))

(execute! pg "create type status as enum ('open', 'it''s \"shut\"')"
  "create table items (id integer primary key, name text, price numeric(10,2), status status, notes jsonb, code char(4), \"Unit, \"\"net\"\"\" text)"
  "insert into items values (1, 'Lamp 100%', 12.50, 'open', '{\"a\": 1}', 'ab', 'kg'), (2, 'O''Neill\\', 3.00, 'it''s \"shut\"', null, 'cd', null),
     (3, 'lamp_shade', null, null, '[1]', null, 'g'), (4, null, 3.01, 'open', '{\"a\":1}', 'ab', '')")
(execute! lite "create table items (id integer primary key, name text, price, status text, notes text, code text, \"Unit, \"\"net\"\"\" text)"
  "insert into items values (1, 'Lamp 100%', 12.5, 'open', '{\"a\": 1}', 'ab', 'kg'), (2, 'O''Neill\\', 3, 'it''s \"shut\"', null, 'cd', null),
     (3, 'lamp_shade', null, null, '[1]', null, 'g'), (4, null, 3.01, 'open', '{\"a\":1}', 'ab', '')")

(define (found link . terms)
  (let* ([relation (read-relation link (if (eq? link pg) "public" "main") "items")]
         [p (read-first link (make-selection relation '() terms) 100)])
    (map (lambda (row) (let ([v (page-value p row 0)]) (if (string? v) (string->number v) v))) (iota (page-count p)))))

(define (items link) (read-relation link (if (eq? link pg) "public" "main") "items"))

;; A string among the terms is a condition.
(define (check-both expected . terms)
  (for-each
    (lambda (link)
      (check-equal? expected (apply found link (map (lambda (t) (if (string? t) (read-condition link (items link) t) t)) terms))))
    (list pg lite)))

(test "each operator finds what SQL says it does, on both databases"
  (check-both '(1 4) (make-term 'equal "status" "open"))
  (check-both '(2) (make-term 'equal "status" "it's \"shut\""))
  (check-both '(2) (make-term 'not-equal "status" "open"))
  (check-both '(2) (make-term 'equal "name" "O'Neill\\"))
  (check-both '(3) (make-term 'null "price" #f))
  (check-both '(1 2 4) (make-term 'not-null "price" #f))
  (check-both '(1 2) (make-term 'one-of "id" (list 1 2 9)))
  (check-both '(1 3) (make-term 'contains "name" "LAMP"))
  (check-both '(1) (make-term 'contains "name" "0%"))
  (check-both '(3) (make-term 'contains "name" "p_s"))
  (check-both '(2) (make-term 'contains "name" "l\\"))
  (check-both '(1 4) (make-term 'equal "code" "ab"))
  (check-both '(4) (make-term 'equal "Unit, \"net\"" ""))
  (check-both '(1 3) (make-term 'anywhere #f "Lamp"))
  (check-both '(1 4) "price > 3 -- more")
  (check-both '(4) "price > 3" (make-term 'null "name" #f)))

(test "text with quotes, brackets, commas or backslashes in it is found anywhere, and never across two columns"
  (for-each
    (lambda (link)
      (execute! link "create table spoken (id integer primary key, t text, u text)"
        "insert into spoken values (1, 'say \"hi\" now', 'x'), (2, 'C:\\dir', null), (3, 'plain', '(a, b)')")
      (let ([relation (read-relation link (if (eq? link pg) "public" "main") "spoken")])
        (check-equal? '(1 1 1 1 0 0 1 2)
          (map (lambda (text) (count-rows link (make-selection relation '() (list (make-term 'anywhere #f text)))))
               '("say \"hi\"" "C:\\dir" "(a, b)" "A, b" "3,plain" "plain,(a" "PLAIN" "a")))))
    (list pg lite)))

(test "a number is compared as one, unrounded"
  (check-equal? '(1 4) (found pg (make-term 'greater "price" "3.001")))
  (check-equal? '(2) (found pg (make-term 'at-most "price" "3.001")))
  (check-equal? '(1 4) (found lite (make-term 'greater "price" 3.001)))
  (check-equal? '(1 2) (found lite (make-term 'less "id" 3))))

(test "a value is not held to the checks of a column's domain to be compared with it"
  (execute! pg "create domain positive as integer check (value > 0)" "create table counted (id positive primary key)" "insert into counted values (1), (2)")
  (let ([relation (read-relation pg "public" "counted")])
    (check-equal? 2 (count-rows pg (make-selection relation '() (list (make-term 'greater "id" "-5")))))
    (check-equal? 1 (page-count (read-after pg (make-selection relation) '("1") 10)))))

(test "only a condition the server has read can be one"
  (check-raises assertion-violation? (make-term 'condition #f "true")))

(test "a type with no = is compared by its text"
  (execute! pg "create table boxes (id integer primary key, j json, p point)" "insert into boxes values (1, '{\"a\":1}', '(1,2)'), (2, '[]', '(3,4)')")
  (let ([relation (read-relation pg "public" "boxes")])
    (for-each
      (lambda (column v) (check-equal? 1 (count-rows pg (make-selection relation '() (list (make-term 'equal column v))))))
      '("j" "p") '("{\"a\":1}" "(1,2)"))))

(test "a term reads as someone would write it"
  (let ([p (read-relation pg "public" "items")] [s (read-relation lite "main" "items")])
    (define (pg-text . arguments) (term-text postgres-dialect p (apply make-term arguments)))
    (define (lite-text . arguments) (term-text sqlite-dialect s (apply make-term arguments)))
    (check-equal? '("status = 'open'" "price > 12.5" "name ilike '%lamp%'" "id in (1, 2)" "name is null" "name = 'O''Neill'" "items::text ilike '%48190%'"
                    "\"Unit, \"\"net\"\"\" <> 'kg'" "price > 3")
      (list (pg-text 'equal "status" "open") (pg-text 'greater "price" "12.5") (pg-text 'contains "name" "lamp") (pg-text 'one-of "id" '("1" "2"))
        (pg-text 'null "name" #f) (pg-text 'equal "name" "O'Neill") (pg-text 'anywhere #f "48190") (pg-text 'not-equal "Unit, \"net\"" "kg")
        (term-text postgres-dialect p (read-condition pg p "price > 3"))))
    (check-equal? '("price = 12.5" "name like '%lamp%'" "name like '%a\\_b%' escape '\\'" "code = X'00ff'")
      (list (lite-text 'equal "price" 12.5) (lite-text 'contains "name" "lamp") (lite-text 'contains "name" "a_b") (lite-text 'equal "code" #vu8(0 255))))
    ;; What is shown finds the same rows as what was sent.
    (check-equal? '(1 4) (found pg (read-condition pg p (pg-text 'equal "status" "open"))))
    (check-equal? '(3) (found lite (read-condition lite s (lite-text 'contains "name" "p_s"))))))

(define (refusal link text)
  (guard (c [(failure? c) (list (failure-message c) (failure-offset c))])
    (read-condition link (items link) text)
    'taken))

(test "a condition is read by the server before it is used, and its mistake placed in it"
  (for-each
    (lambda (text) (check-equal? 'taken (refusal pg text)) (check-equal? 'taken (refusal lite text)))
    '("price > 3" "price > 3 -- why" "(price > 3) or (id = 1)" "exists (select 1 from items i where i.id = items.id)"))
  (check-equal? '("column \"prise\" does not exist" 0) (refusal pg "prise > 3"))
  (check-equal? '("no such column: prise" 11) (refusal lite "id = 1 and prise > 3"))
  (check-equal? 13 (cadr (refusal pg "price > 3 or or id = 1"))))

(test "a text that would leave its brackets, add a statement or take a parameter is refused"
  (for-each
    (lambda (text)
      (check (pair? (refusal pg text)))
      (check (pair? (refusal lite text))))
    '("id = 1) or (id = 2" "id = 1); drop table items; --" "id = 1 then true when id = 2" "id = $1" "select 1" "" "/* id = 1" "'" "id = 1 union select 1"))
  (check (pair? (refusal lite "id = ?")))
  (check-equal? 4 (length (found pg))))

(test "a condition that calls a function which writes changes nothing"
  (execute! pg "create function wipe() returns boolean language sql as 'delete from items; select true'")
  (let* ([link (database-test/server:open-postgres "terms" 'rows)] [relation (read-relation link "public" "items")])
    (check-equal? 'read-only
      (guard (c [(failure? c) (failure-kind c)])
        (read-first link (make-selection relation '() (list (read-condition link relation "wipe()"))) 10)))
    (check-equal? 4 (length (found pg)))))

(test "a foreign key leads to the row it names, and back to those that name it"
  (for-each
    (lambda (link schema)
      (execute! link "create table customers (region text not null, no integer not null, name text, primary key (region, no))"
        (string-append "create table orders (id integer primary key, region text, customer integer, foreign key (region, customer) references "
          (if (eq? link pg) "customers" "Customers (Region, NO)") " on delete cascade)")
        "insert into customers values ('n', 1, 'Ada'), ('s', 1, 'Bo')" "insert into orders values (1, 'n', 1), (2, 's', 1), (3, 'n', 1), (4, null, 1)")
      (let* ([orders (read-relation link schema "orders")] [customers (read-relation link schema "customers")]
             [key (car (relation-foreign-keys orders))] [p (read-first link (make-selection orders) 10)])
        (check-equal? "cascade" (foreign-key-on-delete key))
        (let ([q (read-first link (make-selection customers '() (reference-terms key (whole-values link p 2 (foreign-key-columns key)))) 10)])
          (check-equal? '(1 "Ada") (list (page-count q) (page-value q 0 2)))
          (let ([back (car (read-referrers link schema "customers"))])
            (check-equal? "orders" (foreign-key-table back))
            (check-equal? 2 (count-rows link (make-selection orders '() (referrer-terms back (whole-values link q 0 (foreign-key-other-columns back))))))))
        (check-equal? #f (reference-terms key (whole-values link p 3 (foreign-key-columns key))))))
    (list pg lite) '("public" "main")))

(test "values and names with quotes in them stay what they are, sent and written out"
  (for-each
    (lambda (link v)
      (check-equal? (list (vector v)) (link-query link "select " (bound v (and (eq? link pg) "text"))))
      (check-equal? (list (vector v)) (link-query link "select " (statement-text (link-dialect link) (list (bound v "text"))))))
    (append (map (lambda (v) pg) (iota 6)) (map (lambda (v) lite) (iota 6)))
    (let ([texts '("" "it's" "\\" "\\'; drop table items; --" "$1 $$ ?1 :x" "line\nand\ttab é😀")]) (append texts texts)))
  (check-equal? '(#("a\x0;b" 1.5 -9223372036854775808 #vu8(0 1)))
    (link-query lite "select " (statement-text sqlite-dialect (list (bound "a\x0;b" #f) ", " (bound 1.5 #f) ", " (bound (- (expt 2 63)) #f) ", " (bound #vu8(0 1) #f)))))
  (check-equal? '("status" "\"Status\"" "\"order\"" "\"a b\"" "\"a\"\"b\"" "\"1a\"") (map (lambda (n) (written-name postgres-dialect n)) '("status" "Status" "order" "a b" "a\"b" "1a")))
  (check-equal? "Status" (written-name sqlite-dialect "Status")))

(test "a condition is taken apart at the ands that join all of it, and nowhere where that would change what it says"
  (for-each
    (lambda (text expected) (check-equal? expected (conjuncts 'postgres text)))
    '("a = 1" "a = 1 and b" "a between 1 and 2 and b not between 3 and 4" "(a or b) and c" "a and b or c" "a in (select 1 where x and y or z) AND b" "case when a and b or c then d end and e"
      "a = ' and ' and \"and\" = 2" "a and" "a) and (b" "a -- b\nand c" "not a and b")
    '(("a = 1") ("a = 1" "b") ("a between 1 and 2" "b not between 3 and 4") ("(a or b)" "c") #f ("a in (select 1 where x and y or z)" "b") ("case when a and b or c then d end" "e")
      ("a = ' and '" "\"and\" = 2") #f #f #f ("not a" "b"))))
