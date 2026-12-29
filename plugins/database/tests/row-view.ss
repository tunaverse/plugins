#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (kill-ring) (command-picker)
        (database) (database table) (database grid) (database row) (database value) (database definitions) (database-test server) (database-test shop))

(database-test/shop:make!)

(define-syntax on-both
  (syntax-rules () [(_ name connection body ...) (for-each (lambda (connection) (test (string-append name ", in " connection) (database-test/shop:forget-tables!) (layout:reset-layout) body ...)) '("pg" "lite"))]))

(define open! database-test/shop:open!)
(define press! database-test/shop:press!)
(define texts database-test/shop:texts)
(define go! database-test/shop:go!)
(define (contains? text part) (let ([n (string-length part)]) (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))
(define (field name) (find (lambda (t) (and (>= (string-length t) (string-length name)) (string=? name (substring t 0 (string-length name))))) (texts "database-field")))
(define (shown-name) (buffers:name (views:buffer (layout:selected-view))))
(define (current) (let ([e (find (lambda (e) (test-user:element-attribute e "aria-current")) (append (database-test/shop:elements "database-field") (database-test/shop:elements "database-referrer")))]) (and e (test-user:element-text e))))

(on-both "RET goes into the row, whose fields hold the row referenced and the tables that reference it" c
  (open! c "orders")
  (go! 1 "customer_id")
  (press! "RET")
  (check-equal? (string-append c ":orders row") (shown-name))
  (check (contains? (field "customer_id") "Customer 3"))
  (check (contains? (field "customer_id") "c3@example.org"))
  (check (contains? (field "details") "\"a\": [\n    true,\n    null\n  ]"))
  (check (contains? (field "note") "NULL"))
  (check-equal? "id 2" (car (reverse (texts "database-title"))))
  (check (pair? (filter (lambda (t) (contains? t "lines")) (texts "database-referrer")))))

(on-both "the row view goes along with the rows, and the rows' cell with its field" c
  (open! c "orders")
  (press! "RET n n")
  (check (contains? (field "id") "3"))
  (press! "<down> <down>")
  (check (contains? (current) "status"))
  (press! "q")
  (check-equal? (string-append c ":orders") (shown-name))
  (check-equal? '("status" "sent") (let ([cell (database-test/shop:cell)]) (list (car cell) (if (string=? "3" (car (list-ref (database-test/shop:rows 3) 2))) "sent" #f))))
  (check-equal? '() (texts "database-field")))

(on-both "past the last field stand the tables that reference the row, which # counts and RET lists" c
  (open! c "orders")
  (go! 6 "details")
  (press! "RET <down>")
  (check (contains? (current) "lines"))
  (press! "#")
  (check (contains? (current) "2 rows"))
  (press! "RET")
  (check-equal? (string-append c ":lines") (shown-name))
  (check-equal? '(("7" "1" "7") ("7" "2" "14")) (database-test/shop:rows 5))
  (press! "M-,")
  (check-equal? (string-append c ":orders") (shown-name)))

(on-both "the row view beside the rows goes with them to another table, and M-. follows the field's key" c
  (open! c "orders")
  (press! "RET <down> M-.")
  (check-equal? (string-append c ":customers") (shown-name))
  (check (contains? (field "name") "Customer 2"))
  (press! "V")
  (check-equal? '() (texts "database-field")))

(on-both "v shows a value whole in a buffer that cannot be edited, JSON laid out" c
  (open! c "odd")
  (go! 3 "v")
  (press! "v")
  (check-equal? 5000 (let ([doc (buffers:document (views:buffer (layout:selected-view)))]) (string-length (document:text doc 0 (document:length doc)))))
  (check (buffers:read-only? (views:buffer (layout:selected-view))))
  (press! "q")
  (check-equal? (string-append c ":odd") (shown-name))
  (check (contains? (database-test/shop:refused-by (lambda () (go! 0 "v") (test-user:press! "v"))) "v is NULL here"))
  (check (contains? (database-test/shop:refused-by (lambda () (go! 1 "b") (test-user:press! "v"))) "is binary, 2 B"))
  (open! c "orders")
  (go! 0 "details")
  (press! "v")
  (check (contains? (let ([doc (buffers:document (views:buffer (layout:selected-view)))]) (document:text doc 0 (document:length doc))) "\n  \"n\": 1")))

(on-both "the structure page shows columns, keys, what references the table, indexes and the definition" c
  (open! c "orders")
  (press! "i")
  (let ([page (apply string-append (texts "database-page"))])
    (for-each (lambda (part) (check (contains? page part)))
      '("Columns (6)" "customer_id" "not null" "'pending'" "references" "customers" "Referenced by (1)" "on delete cascade" "Definition")))
  (press! "w")
  (check (contains? (kill-ring:text (kill-ring:current)) "orders"))
  (press! "RET")
  (check-equal? (string-append c ":orders") (shown-name)))

(define (show-beside!) (unless (pair? (texts "database-field")) (press! "V")))

(on-both "with no row to show the row view shows none, and says so" c
  (open! c "orders")
  (show-beside!)
  (check (pair? (texts "database-field")))
  (press! "/")
  (database-test/shop:type! "total < 0")
  (press! "RET")
  (check-equal? '() (texts "database-field"))
  (check (member "No row" (texts "database-title")))
  (press! "f K")
  (check (pair? (texts "database-field"))))

(test "connecting again brings back all of a row, though only the rows' own session had found the loss"
  (database-test/shop:forget-tables!)
  (layout:reset-layout)
  (open! "pg" "customers")
  (show-beside!)
  (check (contains? (apply string-append (texts "database-referrer")) "orders"))
  (database-test/shop:terminate-backends!)
  (database-test/shop:refused-by (lambda () (test-user:press! "s") (database-test/shop:wait-until (lambda () (pair? (texts "database-strip")))) (test-user:press! "s")))
  (press! "g")
  (press! "n #")
  (check (contains? (car (texts "database-strip")) "Connected again at"))
  (check (contains? (apply string-append (texts "database-referrer")) "orders")))

(on-both "going to a column from the row view takes the field along, and what is done next is about that one" c
  (open! c "orders")
  (show-beside!)
  (press! "RET <down> <down>")
  (check (contains? (current) "status"))
  (press! "j")
  (database-test/shop:type! "total")
  (press! "RET")
  (check (contains? (current) "total"))
  (press! "S")
  (check-equal? '("id" "total") (map car (database/table:order (database/grid:grid-table (car (database/grid:all))))))
  (press! "q"))

(test "a long value is laid out and coloured as it is drawn, and w copies it as the server has it"
  (let ([path (string-append (getenv "HOME") "/long.db")])
    (database-test/server:make-sqlite! path "create table t (id integer primary key, j json)"
      "insert into t select 1, json_group_array(json_object('n', value, 'name', 'a name of some length')) from (with recursive n(value) as (select 1 union all select value + 1 from n where value < 100000) select value from n)")
    (database/definitions:put! (database/definitions:make "long" 'sqlite (list (cons "path" path)) 'direct #f 'ask))
    (open! "long" "t")
    (go! 0 "j")
    (let ([start (current-time 'time-monotonic)])
      (press! "v")
      (check-compare < (time-second (time-difference (current-time 'time-monotonic) start)) 10))
    (check-equal? "*value: long:t j*" (shown-name))
    (check (contains? (format "~s" (test-user:screen)) "data-face"))
    (press! "q")))

(test "w copies a value as the server has it, not as it is laid out here"
  (open! "lite" "orders")
  (go! 0 "details")
  (press! "v w")
  (check-equal? "{\"n\": 1, \"a\": [true, null]}" (kill-ring:text (kill-ring:current)))
  (press! "q"))
