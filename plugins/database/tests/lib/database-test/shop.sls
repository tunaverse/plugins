#!tuna
(plugin (database-test shop))
(import (saved) (minibuffer) (buffers) (document) (views) (layout) (modes) (sql) (echo-area) (test-runner) (test-user) (eval-test caught-reports)
        (only (database catalogue) field-name field-type relation-columns) (database definitions) (database connections) (database session) (database waiting) (database table) (database grid) (database going) (database editor) (database runs) (database results) (database-test server))

;; The same small shop in PostgreSQL and in a SQLite file, each a
;; connection: pg and lite. order N, from 1 to 500, is customer
;; N mod 40 + 1's, costs N mod 97 and has a note where N mod 10 is 0.
(define customers 40)
(define orders 500)

(define file (string-append (getenv "HOME") "/shop.db"))

(define %pg
  '("create type order_status as enum ('pending', 'paid', 'sent')"
    "create table customers (id int primary key, name text not null, email text unique not null)"
    "insert into customers select i, 'Customer ' || i, 'c' || i || '@example.org' from generate_series(1, 40) i"
    "create table orders (id bigint primary key, customer_id int not null references customers (id), status order_status not null default 'pending',
                          total numeric(10,2) not null, note text, details jsonb)"
    "insert into orders select i, i % 40 + 1, (array['pending', 'paid', 'sent'])[i % 3 + 1]::order_status, i % 97, case when i % 10 = 0 then 'Note ' || i end, '{\"n\": 1, \"a\": [true, null]}'
     from generate_series(1, 500) i"
    "create table lines (order_id bigint references orders (id) on delete cascade, line int, quantity int, primary key (order_id, line))"
    "insert into lines select i, j, i * j from generate_series(1, 500) i, generate_series(1, 2) j"
    "create view prices as select id, total from orders"
    "create view slow as select id, total from orders, pg_sleep(0.3)"
    "create table blank (id int primary key, why text)"
    "create table odd (id int primary key, v text, b bytea)"
    "insert into odd values (1, null, null), (2, '', '\\x00ff'), (3, E'  a\\tb\\n ', null), (4, repeat('long ', 1000), decode(repeat('ab', 5000), 'hex'))"
    "create function late(o bigint) returns boolean language sql as 'select true'"
    "comment on table orders is 'One row for each order.'"
    "analyze"))

(define %lite
  '("create table customers (id integer primary key, name text not null, email text unique not null)"
    "with recursive n(i) as (select 1 union all select i + 1 from n where i < 40) insert into customers select i, 'Customer ' || i, 'c' || i || '@example.org' from n"
    "create table orders (id integer primary key, customer_id int not null references customers (id), status text not null default 'pending', total numeric not null, note text, details json)"
    "with recursive n(i) as (select 1 union all select i + 1 from n where i < 500)
     insert into orders select i, i % 40 + 1, case i % 3 when 0 then 'pending' when 1 then 'paid' else 'sent' end, i % 97, case when i % 10 = 0 then 'Note ' || i end, '{\"n\": 1, \"a\": [true, null]}' from n"
    "create table lines (order_id integer references orders (id) on delete cascade, line int, quantity int, primary key (order_id, line)) without rowid"
    "insert into lines select id, 1, id from orders union all select id, 2, id * 2 from orders"
    "create view prices as select id, total from orders"
    "create table blank (id integer primary key, why text)"
    "create table odd (id integer primary key, v text, b blob)"
    "insert into odd values (1, null, null), (2, '', x'00ff'), (3, '  a' || char(9) || 'b' || char(10) || ' ', null), (4, replace(hex(zeroblob(1000)), '00', 'long '), zeroblob(5000))"
    "create table codes (id integer primary key, code text, n numeric)"
    "insert into codes values (1, '007', 7), (2, '7', 7), (3, '1.50', 1.5), (4, '1.5', 1.5), (5, '1/2', 100), (6, '12345678901234567890', 12345678901234567890.0)"
    "create table things (id integer primary key, loose, raw blob)"
    "insert into things values (1, 5, 5), (2, 50, 50), (3, 7, 7), (4, '5', '5'), (5, '007', '007'), (6, 1.5, 1.5)"
    "create view counted as select id, loose, raw, (select count(*) from orders o where o.id <= case when things.id < 3 then 2 else 20 end) as n from things"
    "analyze"))

(define (make!)
  (database-test/server:start-postgres!)
  (database-test/server:psql "postgres" "create database shop" "create database other")
  (apply database-test/server:psql "shop" %pg)
  (apply database-test/server:make-sqlite! file %lite)
  (define-connections!))

(define (define-connections!)
  (database/definitions:put! (database/definitions:make "pg" 'postgres (database-test/server:settings "shop") 'direct 'development 'file))
  (database/definitions:put! (database/definitions:make "lite" 'sqlite (list (cons "path" file)) 'direct #f 'ask)))

(define (schema connection)
  (if (eq? 'sqlite (database/definitions:kind (database/definitions:named connection))) "main" "public"))

;;; What the user sees

(define (view) (layout:selected-view))
(define (grid) (or (database/grid:in (view)) (error 'database-test/shop:grid "the selected view shows no rows" (buffers:name (views:buffer (view))))))
(define (table) (database/grid:grid-table (grid)))
(define (said) (echo-area:current-message))

(define (echo) (apply string-append (texts "echo-area-message")))

(define (elements class) (test-user:elements (test-user:screen) class))
(define (texts class) (map test-user:element-text (elements class)))
(define (bar) (let ([found (texts "database-bar")]) (and (pair? found) (car found))))

(define (wait-until done?)
  (test-runner:wait-until done? (lambda () (format "in ~s, said ~s" (buffers:name (views:buffer (view))) (said))))
  (test-user:settle))

(define (busy?) (or (and (not (minibuffer:current-prompt)) (exists database/runs:working? (database/editor:all))) (%sessions-busy?)))
(define (%sessions-busy?) (exists (lambda (c) (exists %pending (database/connections:sessions c))) (database/connections:all)))

;; A request waits in its session, whose state is not busy yet, until the
;; session's thread takes it up, which a loaded machine may be slow to do.
;; The procedure is kept: making it anew at each look takes longer than the
;; look, and rest! looks often.
(define %pending
  (let ([look #f])
    (lambda (s)
      (unless look
        (set! look (eval-in-module '(lambda (s) (or (eq? (%session-state s) 'connecting) (pair? (%session-queue s)) (and (%session-current s) #t))) '(database session))))
      (look s))))

(define (rest!)
  (test-user:settle)
  (let loop ([quiet 0])
    (when (fx< quiet 2)
      (let ([was? (busy?)])
        (test-runner:wait-until (lambda () (not (busy?))))
        (test-user:settle)
        (loop (if was? 0 (fx+ quiet 1)))))))

(define (press! keys) (test-user:press! keys) (rest!))
(define (type! text) (test-user:type! text) (rest!))

(define (open! connection name)
  (database/going:open-table! connection #f (schema connection) name)
  (test-user:settle)
  (test-runner:wait-until (lambda () (memq (database/table:stage (table)) '(ready failed))))
  (rest!))

(define (forget-tables!)
  (for-each database/waiting:clear! (database/waiting:subjects))
  (for-each (lambda (g) (buffers:kill! (database/grid:grid-buffer g))) (database/grid:all))
  (saved:set! database/grid:looks '())
  (test-user:settle))

(define (cell)
  (let-values ([(i k) (database/grid:point-cell (grid) (view))])
    (let ([range (database/grid:cell-range (grid) i k)])
      (list (column-name k) (document:text (buffers:document (views:buffer (view))) (car range) (cdr range))))))

(define (column-name k) (vector-ref (list->vector (columns)) k))

(define (columns)
  (let ([g (grid)]) (map (lambda (k) (field-name (database/grid:field g k))) (iota (database/grid:column-count g)))))

(define (rows n) (map (lambda (i) (row i)) (iota (fxmin n (database/grid:rows (grid))))))

(define (row i)
  (map (lambda (k) (let ([range (database/grid:cell-range (grid) i k)]) (document:text (buffers:document (views:buffer (view))) (car range) (cdr range))))
       (iota (database/grid:column-count (grid)))))

(define (first-column n) (map car (rows n)))

(define (go! i name)
  (let loop ([k 0]) (if (string=? name (column-name k)) (database/grid:go! (grid) (view) i k) (loop (fx+ k 1))))
  (test-user:settle))

;; What a command says as it refuses, which would else fail the file.
(define (refused-by thunk)
  (eval-test/caught-reports:during (lambda () (echo-area:message! "") (thunk) (wait-until (lambda () (not (member (said) '(#f "")))))))
  (said))

;; Locks a table of pg while thunk runs, so that whoever reads it waits.
(define (with-locked name thunk)
  (let ([link (database-test/server:open-postgres "shop" 'sql)])
    ((eval-in-module 'link-run '(database-test server)) link "begin")
    ((eval-in-module 'link-run '(database-test server)) link (string-append "lock table " name " in access exclusive mode"))
    ;; A pause of thunk's would run a winder.
    (guard (c [#t ((eval-in-module 'link-close! '(database-test server)) link) (raise c)]) (thunk))
    ((eval-in-module 'link-close! '(database-test server)) link)))

(define (terminate-backends!)
  (database-test/server:psql "postgres" "select pg_terminate_backend(pid) from pg_stat_activity where application_name = 'Tuna'"))

;;; SQL

;; A SQL buffer of a connection, shown and with point at the text's
;; start, or where it has the mark ⌁.
(define (sql! connection name text)
  (let* ([at (let loop ([i 0]) (cond [(fx= i (string-length text)) #f] [(char=? #\⌁ (string-ref text i)) i] [else (loop (fx+ i 1))]))]
         [text (if at (string-append (substring text 0 at) (substring text (fx+ at 1) (string-length text))) text)] [b (or (buffers:find name) (buffers:make name ""))])
    (layout:reset-layout)
    (unless (eq? sql:mode (modes:major-mode b)) (modes:set-major-mode sql:mode b))
    (buffers:replace! b 1 (fx- (document:length (buffers:document b)) 1) text)
    (layout:switch-to-buffer b)
    (database/editor:tie! b (cons connection #f))
    (views:set-mark! (view) #f)
    (views:set-point! (view) (sql:buffer-position b (or at 0)))
    (test-user:settle)
    b))

(define (run-buffer! connection name text)
  (let ([b (sql! connection name text)]) (press! "C-c C-b") b))

(define (runs) (map (lambda (text) (%without-times (%without-icon text))) (texts "database-run")))

;; An icon's word is read out and not seen.
(define (%without-icon text)
  (let ([word (find (lambda (word) (and (fx>= (string-length text) (string-length word)) (string=? word (substring text 0 (string-length word))))) '("done" "failed" "undone" "did not run to its end" "waiting" "running"))])
    (if word (substring text (string-length word) (string-length text)) text)))
(define (message) (let ([found (texts "database-notice")]) (and (pair? found) (car found))))

;; Every time is as long as the machine makes it.
(define (%without-times text)
  (let loop ([chars (string->list text)] [kept '()])
    (cond
      [(null? chars) (list->string (reverse kept))]
      [(and (memv (car chars) '(#\, #\<)) (%time-end chars)) => (lambda (rest) (loop rest kept))]
      [else (loop (cdr chars) (cons (car chars) kept))])))

;; Past ", 12 ms" or ", 1.2 s", where chars begin so.
(define (%time-end chars)
  (let loop ([rest (cdr chars)] [digits? #f])
    (cond
      [(null? rest) #f]
      [(memv (car rest) '(#\space #\< #\.)) (loop (cdr rest) digits?)]
      [(char-numeric? (car rest)) (loop (cdr rest) #t)]
      [(not digits?) #f]
      [(and (char=? #\m (car rest)) (pair? (cdr rest)) (char=? #\s (cadr rest))) (cddr rest)]
      [(and (char=? #\s (car rest)) (or (null? (cdr rest)) (char=? #\, (cadr rest)))) (cdr rest)]
      [else #f])))

(define (results-view) (find (lambda (v) (database/results:in v)) (layout:views)))
(define (results-grid) (database/grid:in (results-view)))
(define (result-rows n)
  (let ([g (results-grid)] [doc (buffers:document (views:buffer (results-view)))])
    (map (lambda (i) (map (lambda (k) (let ([range (database/grid:cell-range g i k)]) (document:text doc (car range) (cdr range)))) (iota (database/grid:column-count g)))) (iota (fxmin n (database/grid:rows g))))))
(define (result-columns) (let ([r (database/grid:relation (results-grid))]) (map (lambda (f) (list (field-name f) (field-type f))) (vector->list (relation-columns r)))))

(define (bars) (texts "database-bar"))
