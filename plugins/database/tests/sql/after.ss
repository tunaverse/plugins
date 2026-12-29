#!tuna
(import (tuna) (test) (test-runner) (test-user) (auto-mode) (files) (buffers) (layout) (views) (options) (sql) (database) (database definitions) (database connections) (database session) (database editor) (database runs) (database history) (database-test server) (database-test shop))

(test "a buffer has its connection again and connects as it is run"
  (let* ([b (files:visit (string-append (getenv "HOME") "/a.sql"))] [e (database/editor:of b)])
    (check e)
    (check-equal? '("kept" #f () sqlite) (list (database/editor:name e) (database/editor:session e) (database/connections:all) (buffers:with-buffer b (sql:dialect))))
    (check-equal? #f (database/runs:latest e))
    (layout:switch-to-buffer b)
    (test-user:settle)
    (check-equal? '() (database/connections:all))
    (database-test/shop:press! "C-c C-c")
    (check-equal? '(("1") ("2")) (database-test/shop:result-rows 5))))

(test "the connection's own SQL buffer has its text and its connection, and the history is there"
  (let ([b (buffers:find "*sql: kept*")])
    (check b)
    (check-equal? '("select 7 as mine" "kept") (list (sql:buffer-text b) (database/editor:name (database/editor:of b))))
    (check-equal? '("select * from t") (map car (database/history:items "kept")))))
