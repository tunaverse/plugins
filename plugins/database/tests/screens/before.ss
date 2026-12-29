#!tuna
(import (tuna) (test-runner) (test-user) (layout) (views) (options) (database) (database definitions) (database table) (database grid) (database going) (database-test server) (database-test shop))

(define path (string-append (getenv "HOME") "/kept.db"))
(database-test/server:make-sqlite! path "create table t (id integer primary key, a text, b text)" "insert into t values (1, 'x', 'z'), (2, 'y', 'y'), (3, 'z', 'x')")
(database/definitions:put! (database/definitions:make "kept" 'sqlite (list (cons "path" path)) 'direct #f 'ask))
(database-test/shop:open! "kept" "t")
(database-test/shop:go! 0 "a")
(database-test/shop:press! "s s")
(database-test/shop:press! "<right> c h C-g }")
(database-test/shop:press! "/")
(database-test/shop:type! "id > 1")
(database-test/shop:press! "RET i")
