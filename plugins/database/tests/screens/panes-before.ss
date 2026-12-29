#!tuna
(import (tuna) (test-runner) (test-user) (layout) (views) (database) (database definitions) (database table) (database grid) (database-test server) (database-test shop))

(define path (string-append (getenv "HOME") "/panes.db"))
(database-test/server:make-sqlite! path "create table t (id integer primary key, a text)" "insert into t values (1, 'x'), (2, 'y')")
(database/definitions:put! (database/definitions:make "panes" 'sqlite (list (cons "path" path)) 'direct #f 'ask))
(database-test/shop:open! "panes" "t")
(database-test/shop:go! 0 "a")
(database-test/shop:press! "V")
(database-test/shop:press! "e C-a C-k")
(database-test/shop:type! "z")
(database-test/shop:press! "RET")
;; The value is read by the database before the change waits.
(database-test/shop:wait-until (lambda () (equal? (database-test/shop:said) "1 change waits: x shows the SQL")))
(database-test/shop:press! "x")
