#!tuna
(import (tuna) (test) (eval-test caught-reports) (test-runner) (test-user) (buffers) (document) (views) (layout) (ui) (files) (command-picker) (echo-area) (processes)
        (database) (database definitions) (database connections) (database table) (database grid) (database tree) (database structure) (database form) (database going)
        (database-test server) (database-test shop))

(define press! database-test/shop:press!)
(define type! database-test/shop:type!)
(define texts database-test/shop:texts)
(define (contains? text part) (let ([n (string-length part)]) (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))
(define (shown-name) (buffers:name (views:buffer (layout:selected-view))))
(define (inputs) (texts "database-input"))
(define (form-text) (let ([d (buffers:document (views:buffer (layout:selected-view)))]) (document:text d 0 (document:length d))))
(define (tree-labels) (map (lambda (row) (let ([key (ui:tree-row-key row)]) (list (car key) (car (reverse (list-head key (min 5 (length key)))))))) (ui:tree-rows (database/tree:buffer))))
(define (go-to-row! key) 
  (let loop ([n 0])
    (let ([row (ui:tree-row-at (layout:selected-view))])
      (unless (equal? key (list-head (ui:tree-row-key row) (min (length key) (length (ui:tree-row-key row)))))
        (when (= n 60) (error 'go-to-row! "no such row" key))
        (test-user:press! (if (= n 0) "C-u 6 0 p" "n"))
        (loop (+ n 1))))))
(define (row-text key) (go-to-row! key) (test-user:element-text (find (lambda (e) (equal? "true" (test-user:element-attribute e "aria-current"))) (database-test/shop:elements "ui-tree-row"))))

(test "with no connection yet, M-x database says how to add one"
  (press! "M-x")
  (type! "database:database")
  (press! "RET")
  (check-equal? '("No connection yet") (texts "ui-tree-label"))
  (check (contains? (car (texts "database-form")) "No connection yet. Tuna opens SQLite files and PostgreSQL servers.")))

(database-test/shop:make!)
(for-each database/definitions:remove! (database/definitions:all))

(define (field! text) (press! "C-a C-k") (type! text))

(test "the form is filled in from a URL, whose password goes from the field at once"
  (press! "+")
  (check-equal? "*new connection*" (shown-name))
  (type! "postgresql://tester:hush@db.example:5433/shop?sslmode=require&application_name=x")
  (press! "TAB")
  (let ([form (car (texts "database-form"))])
    (for-each (lambda (part) (check (contains? form part))) '("postgresql://tester@db.example:5433/shop" "db.example" "5433" "tester"))
    (check (not (contains? form "hush"))))
  (check-equal? '("PostgreSQL" "Directly" "Keep it in Tuna" "Required" "None")
    (map test-user:element-text (filter (lambda (e) (equal? "true" (test-user:element-attribute e "aria-pressed"))) (database-test/shop:elements "database-choice")))))

(test "undoing brings no password back, whichever part of the URL it stood in, nor does a URL that is refused keep it"
  (check (contains? (database-test/shop:refused-by (lambda () (test-user:press! "C-/"))) "no further undo"))
  (check (not (contains? (form-text) "hush")))
  (for-each
    (lambda (url)
      (press! "S-TAB C-a C-k")
      (type! url)
      (press! "TAB")
      (check (contains? (database-test/shop:refused-by (lambda () (test-user:press! "C-/"))) "no further undo"))
      (check-equal? (list url #f) (list url (contains? (form-text) "hush"))))
    '("postgresql://tester:hush/hush@db.example/shop" "postgresql://tester:1/hush@db.example/shop" "postgresql://tester:a@b/hush@db.example/shop" "postgresql://tester:hush?hush@db.example/shop"
      "POSTGRESQL://tester:hush@db.example/shop" "tester:hush@db.example/shop" "host=db.example password=hush" "host=db.example password = 'hush it\\'s hush' port=1" "postgresql://tester@db.example/shop?sslpassword=hush"
      "postgresql://tester:hush@db.example:nonsense/shop" "postgresql://tester@db.example:5433/shop?password=hush&sslmode=require&application_name=x")))

(test "the name a URL offers is replaced by the one typed"
  (type! "till")
  (check-equal? "till" (cadr (inputs)))
  (press! "C-a C-k")
  (type! "shop"))

(test "C-a, C-k and C-e stay in their field, and what is typed goes there though the one beside it is on its line"
  (press! "TAB TAB C-a C-k")
  (type! "elsewhere")
  (press! "C-a C-e")
  (type! ".example")
  (press! "TAB C-a C-k")
  (type! "1")
  (check-equal? '("elsewhere.example" "1") (list-head (cddr (inputs)) 2))
  (press! "S-TAB S-TAB S-TAB"))

(test "typing outside a field is refused, and choices go by arrows, showing what each needs"
  (press! "TAB <right>")
  (check (contains? (car (texts "database-form")) "SSH host"))
  (press! "<right>")
  (check (not (contains? (car (texts "database-form")) "SSH host")))
  (check (contains? (car (texts "database-form")) "Container"))
  (press! "<left> <left>")
  (check (contains? (database-test/shop:refused-by (lambda () (test-user:press! "x"))) "Text goes in the fields")))

(test "Test says what the server answers, or why there is no connection, and saves nothing"
  (press! "TAB")
  (field! database-test/server:folder)
  (press! "TAB")
  (field! "5432")
  (press! "TAB TAB TAB <right> <right>")
  ;; Nothing to choose about a socket.
  (check (contains? (database-test/shop:refused-by (lambda () (test-user:press! "TAB <left>"))) "reached by a socket"))
  (press! "C-c C-t")
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (filter (lambda (t) (contains? t "answered in")) (texts "database-form-result")))))
  (check (contains? (car (texts "database-form-result")) "PostgreSQL 1"))
  (check-equal? '() (database/definitions:all)))

(test "Save and connect keeps the connection and shows its tables"
  (press! "C-c C-c")
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (texts "database-facts"))))
  (check-equal? "shop" (shown-name))
  (check-equal? '("shop") (map database/definitions:name (database/definitions:all)))
  (check-equal? 'file (database/definitions:password (car (database/definitions:all))))
  (check (contains? (car (texts "database-facts")) "customers")))

(test "a connection changed to another file shows that one's tables, and no page of the one before stays"
  (let ([path (lambda (name) (string-append (getenv "HOME") "/" name ".db"))])
    (for-each (lambda (name) (database-test/server:make-sqlite! (path name) (format "create table in_~a (id integer primary key)" name))) '("old" "new"))
    (database/definitions:put! (database/definitions:make "moving" 'sqlite (list (cons "path" (path "old"))) 'direct #f 'ask))
    (database/structure:show! "moving" #f "main" "in_old" #f "in_old")
    (database/structure:show! "moving" #f "main" #f #f #f)
    (test-runner:wait-until (lambda () (test-user:settle) (pair? (texts "database-facts"))))
    (check (contains? (car (texts "database-facts")) "in_old"))
    (database/form:show! (database/definitions:named "moving"))
    (press! "S-TAB C-a C-k")
    (type! (path "new"))
    (test-user:press! "C-c C-c")
    (test-runner:wait-until (lambda () (test-user:settle) (pair? (texts "database-facts"))))
    (check-equal? '("moving" #t #f) (list (shown-name) (contains? (car (texts "database-facts")) "in_new") (buffers:find "moving:in_old structure")))
    (layout:quit-view)
    (database/structure:forget-connection! "moving")
    (database/definitions:remove! (database/definitions:named "moving"))
    (database-test/shop:open! "shop" "orders")))

(test "a connection changed to another server closes the tables of the one before"
  (check (buffers:find "shop:orders"))
  (database/form:show! (database/definitions:named "shop"))
  (database-test/shop:rest!)
  (press! "TAB TAB TAB")
  (field! "5433")
  (test-user:press! "C-c C-c")
  (test-runner:wait-until (lambda () (test-user:settle) (not (buffers:find "shop:orders"))))
  (check-equal? "5433" (database/definitions:setting (database/definitions:named "shop") "port"))
  (database-test/shop:rest!))

(test "a name that is taken is refused where it stands"
  (press! "M-x")
  (type! "database:add-connection")
  (press! "RET TAB")
  (type! "shop")
  (check (contains? (database-test/shop:refused-by (lambda () (test-user:press! "C-c C-c"))) "There is a connection shop already"))
  (press! "C-c C-k")
  (check-equal? "shop" (shown-name)))

(database-test/shop:define-connections!)

(define (tree!) (layout:select! (layout:display-buffer (database/tree:buffer))) (database-test/shop:rest!))

(test "the tree shows a server's databases, the connection's own open with its first schema, and a file's tables under it"
  (tree!)
  (check-equal? '(connection connection connection) (map car (tree-labels)))
  (check (contains? (row-text '(connection "pg")) "not connected"))
  (press! "TAB")
  (check (member '(database "other") (tree-labels)))
  (check (member '(object "orders") (tree-labels)))
  (check (contains? (row-text '(schema "pg" #f "public")) "5 tables"))
  (check (contains? (row-text '(object "pg" #f "public" "orders")) "~500"))
  (check (contains? (row-text '(object "pg" #f "public" "prices")) "view"))
  (check (contains? (row-text '(group "pg" #f "public" functions)) "1"))
  (go-to-row! '(connection "lite"))
  (press! "TAB")
  (check (contains? (row-text '(object "lite" #f "main" "customers")) "~40")))

(test "a table's columns stand under it, and RET shows the rows, i the structure"
  (go-to-row! '(object "pg" #f "public" "orders"))
  (press! "TAB")
  (check (contains? (row-text '(column "pg" #f "public" "orders" "customer_id")) "int4"))
  (press! "RET")
  (check-equal? "pg:orders" (shown-name))
  (check-equal? "customer_id" (car (database-test/shop:cell)))
  (tree!)
  (go-to-row! '(object "lite" #f "main" "customers"))
  (press! "i")
  (check-equal? "lite:customers structure" (shown-name)))

(test "the tree marks the table the user turns to, where its branch is open"
  (define (marked) (let ([row (ui:tree-row-at (car (views:showing (database/tree:buffer))))]) (list-head (ui:tree-row-key row) 5)))
  (press! "C-x 3")
  (tree!)
  (go-to-row! '(connection "lite"))
  (layout:select! (find (lambda (v) (not (eq? (views:buffer v) (database/tree:buffer)))) (layout:views)))
  (database-test/shop:open! "lite" "customers")
  (database-test/shop:open! "pg" "orders")
  (check-equal? '(object "pg" #f "public" "orders") (marked))
  (press! "J")
  (type! "customers")
  (press! "RET")
  (check-equal? '(object "pg" #f "public" "customers") (marked))
  (layout:reset-layout))

(test "j goes to a table by name, and l to one of another database"
  (database-test/shop:open! "pg" "orders")
  (press! "J")
  (type! "custo")
  (press! "RET")
  (check-equal? "pg:customers" (shown-name))
  (database-test/server:psql "other" "create table there (id int primary key)" "insert into there values (7)")
  (press! "@ l")
  (type! "other")
  (press! "RET")
  (press! "RET")
  (check-equal? "pg/other:there" (shown-name))
  (test-runner:wait-until (lambda () (eq? 'ready (database/table:stage (database-test/shop:table)))))
  (check-equal? '("7") (database-test/shop:first-column 1)))

(test "a lost connection is said over the rows, which stay, refuses what needs it, and g connects again"
  (database-test/shop:open! "pg" "orders")
  (database-test/shop:terminate-backends!)
  (database-test/shop:refused-by (lambda () (test-user:press! "s") (database-test/shop:wait-until (lambda () (pair? (texts "database-strip")))) (test-user:press! "s")))
  (check (contains? (car (texts "database-strip")) "Connection lost at"))
  (check-equal? "Not connected to pg. g connects again" (database-test/shop:said))
  (check-equal? '("1" "2") (database-test/shop:first-column 2))
  (press! "n <right> w")
  (check (contains? (database-test/shop:said) "Copied"))
  (press! "g")
  (check (contains? (car (texts "database-strip")) "Connected again at"))
  (press! "g")
  (check-equal? '() (texts "database-strip")))

(test "disconnecting keeps the rows, and closing the connection's definition takes its buffers"
  (press! "@ d")
  (check (contains? (car (texts "database-strip")) "Not connected."))
  (press! "g")
  (check-equal? '(1 2) (map string->number (database-test/shop:first-column 2)))
  (test-user:press! "@ D")
  (test-user:type! "yes")
  (press! "RET")
  (check (not (database/definitions:named "pg")))
  (check (not (buffers:find "pg:orders"))))

(test "a server that is not there is said where the rows would be"
  (database/definitions:put! (database/definitions:make "away" 'postgres '(("host" . "/nowhere") ("dbname" . "x")) 'direct 'production 'file))
  (database-test/shop:open! "away" "t")
  (check (contains? (car (texts "database-notice")) "Not connected to away."))
  (check (contains? (car (texts "database-environment")) "production"))
  (check (pair? (filter (lambda (t) (contains? t "Try again")) (texts "ui-button")))))

(test "visiting a SQLite file, however it is named, shows its tables and keeps it as a connection; its bytes can still be visited"
  (let ([path (string-append (getenv "HOME") "/data.bin")])
    (database-test/server:make-sqlite! path "create table t (id integer primary key)" "insert into t values (1)")
    (layout:switch-to-buffer (files:visit path))
    (test-runner:wait-until (lambda () (test-user:settle) (pair? (texts "database-facts"))))
    (check-equal? "data.bin" (shown-name))
    (check (database/definitions:named "data.bin"))
    (test-user:press! "n <down>")
    (press! "RET")
    (check-equal? "data.bin:t" (shown-name))
    (check (eq? (files:visit path) (files:visit path)))
    (check-equal? path (files:path (files:visit-literally path)))))

(test "what a file holds is a list that n and p go through"
  (layout:switch-to-buffer (files:visit (string-append (getenv "HOME") "/shop.db")))
  (test-runner:wait-until (lambda () (test-user:settle) (pair? (texts "database-facts"))))
  (press! "M-< n n RET")
  (check (contains? (shown-name) "lite:")))

(test "a file that only begins as a database does is a file like any other, and no connection"
  (let ([path (string-append (getenv "HOME") "/broken.db")])
    (call-with-port (open-file-output-port path (file-options no-fail)) (lambda (p) (put-bytevector p (string->utf8 "SQLite format 3\x0;")) (put-bytevector p (make-bytevector 400 7))))
    (check-equal? path (files:path (files:visit path)))
    (check (contains? (database-test/shop:said) "broken.db does not open as a database"))
    (check (not (database/definitions:named "broken.db")))
    (check-equal? '() (filter (lambda (c) (string=? "a file being opened" (database/connections:name c))) (database/connections:all)))))

(test "a file another program writes to is said to have changed"
  (database-test/shop:open! "data.bin" "t")
  (let ([link (database-test/server:open-sqlite (string-append (getenv "HOME") "/data.bin") 'sql)])
    ((eval-in-module 'link-run '(database-test server)) link "insert into t values (2)")
    ((eval-in-module 'link-close! '(database-test server)) link))
  (database/table:note-changed! (database-test/shop:table) "the file changed")
  (test-user:settle)
  (check (contains? (database-test/shop:bar) "read before the file changed at"))
  (press! "g")
  (check-equal? '("1" "2") (database-test/shop:first-column 3)))

(test "open tables, their looks and structure pages come back after a restart, and a filter that does not is told of"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file) (let-values ([(status output) (test-runner:run-file file home)]) (check-equal? '(0 "") (list status output))))
      '("screens/before.ss" "screens/after.ss"))))

(test "after a restart a view that showed the row view or Changes shows the table or is gone"
  (let ([home (string-append (getenv "HOME") "/panes")])
    (for-each
      (lambda (file) (let-values ([(status output) (test-runner:run-file file home)]) (check-equal? '(0 "") (list status output))))
      '("screens/panes-before.ss" "screens/panes-after.ss"))))

(test "the tree lets go of a table whose buffer is killed"
  (tree!)
  (database-test/shop:open! "lite" "orders")
  (tree!)
  (let ([held (begin (database-test/shop:open! "lite" "customers") (weak-cons (database-test/shop:grid) (quote ())))])
    (press! "C-g")
    (database/going:forget-tables! "lite")
    (test-user:settle)
    (test-runner:wait-until (lambda () (test-runner:collect-garbage) (bwp-object? (car held))))))
