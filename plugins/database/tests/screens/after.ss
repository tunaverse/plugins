#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (layout) (views) (database) (database connections) (database table) (database grid) (database going) (database-test shop))

(define (strips) (database-test/shop:texts "database-strip"))

(test "nothing connects until a view shows the table, and then it is as it was left"
  (check-equal? '() (database/connections:all))
  (let ([b (buffers:find "kept:t")])
    (check (and b #t))
    (check-equal? 'unread (database/table:stage (database/grid:grid-table (database/grid:of b))))
    (layout:switch-to-buffer b)
    (test-runner:wait-until (lambda () (eq? 'ready (database/table:stage (database-test/shop:table)))))
    (database-test/shop:rest!)
    (check-equal? '("id" "a") (database-test/shop:columns))
    (check-equal? '(("3" "z") ("2" "y") ("1" "x")) (database-test/shop:rows 3))
    (check-equal? '("The filter was not kept.") (strips))
    (database-test/shop:press! "g")
    (check-equal? '() (strips))))

(test "a page about a structure is open again, and read when a view shows it"
  (let ([b (buffers:find "kept:t structure")])
    (check (and b #t))
    (layout:switch-to-buffer b)
    (database-test/shop:wait-until (lambda () (pair? (database-test/shop:texts "database-fact"))))
    (check (pair? (database-test/shop:texts "database-mark-key")))))
