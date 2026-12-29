#!tuna
(import (tuna) (test-runner) (database driver) (database postgres) (database session))

(define folder (call-with-input-file "server" read))

(define s
  (database/session:make "busy" postgres-driver
    (lambda (failure) (make-opening (list (cons "host" folder) (cons "port" "5432") (cons "user" "tester") (cons "dbname" "busy")) 'sql #f #f))))

(database/session:start! s #f (lambda (link tell) (link-run link "update slow set n = 2 where pg_sleep(0.1) is not null")) (lambda (how detail) (void)))
(test-runner:wait-until (lambda () (eq? 'busy (database/session:state s))))
