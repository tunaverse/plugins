#!tuna
(import (tuna) (test) (test-runner) (processes) (database driver) (database session) (database definitions) (database connections) (database-test server))

(define pgbouncer (or (getenv "TUNA_TEST_PGBOUNCER") (find file-exists? '("/usr/sbin/pgbouncer")) (processes:program-path "pgbouncer")))
(unless pgbouncer (test-runner:skip-file "PgBouncer is not installed"))
(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database pooled")
(database-test/server:psql "pooled" "create table t (id int primary key)" "insert into t values (1)")

;; One server connection for everyone, so whatever one client leaves on it
;; the next one gets.
(define (with-bouncer mode ignored proc)
  (let ([folder (format "~a/~a-~a" database-test/server:folder mode (if (string=? ignored "") "refuses" "ignores"))] [process #f] [ready? #f])
    (mkdir folder #o700)
    (call-with-output-file (string-append folder "/ini")
      (lambda (p)
        (fprintf p "[databases]\npooled = host=~a port=5432 dbname=pooled user=tester\n[pgbouncer]\nlisten_addr =\nlisten_port = 6432\nunix_socket_dir = ~a\nauth_type = any\npool_mode = ~a\ndefault_pool_size = 1\nserver_reset_query =\nignore_startup_parameters = extra_float_digits~a\n"
          database-test/server:folder folder mode ignored)))
    (set! process
      (processes:start pgbouncer (list (string-append folder "/ini")) (lambda (bytes end) (void)) (lambda (status) (void))
        (processes:options [separate-stderr #t] [query-on-exit #f])))
    (test-runner:wait-until (lambda () (file-exists? (string-append folder "/.s.PGSQL.6432"))) (lambda () (utf8->string (processes:error-output process))))
    (dynamic-wind void (lambda () (proc folder)) (lambda () (when (eq? 'running (task-state (current-task))) (processes:stop! process))))))

(define (application folder sql)
  (let-values ([(status output errors)
                (processes:run (string-append database-test/server:programs "/psql") (list "-X" "-q" "-A" "-t" "-h" folder "-p" "6432" "-U" "tester" "-d" "pooled" "-c" sql) #f
                  (processes:options [separate-stderr #t]))])
    (string-append (utf8->string output) (utf8->string errors))))

(define settings "select string_agg(name || '=' || setting, ',' order by name) from pg_settings where source in ('session', 'client') and name <> 'application_name'")

(define (refusal folder)
  (let* ([c (database/connections:open (database/definitions:make "pooled" 'postgres (list (cons "host" folder) (cons "port" "6432") (cons "user" "tester") (cons "dbname" "pooled")) 'direct #f 'file))]
         [s (database/connections:rows c)] [more (database/connections:add-session! c)] [ended '()])
    (for-each
      (lambda (s) (database/session:start! s #f (lambda (link tell) (link-query link "select count(*) from t")) (lambda (how detail) (set! ended (cons how ended)))))
      (list s more))
    (test-runner:wait-until (lambda () (= 2 (length ended))))
    (let ([why (map database/session:why (list s more))])
      (database/connections:close! c)
      (for-each database/session:wait-closed (list s more))
      (cons ended why))))

(define (holds? text part)
  (let ([n (string-length part)]) (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(for-each
  (lambda (mode ignored)
    (test (format "through a pooler in ~a mode that ~a a connection's settings, browsing says it needs a connection of its own and leaves nothing behind" mode (if (string=? ignored "") "refuses" "drops"))
      (with-bouncer mode ignored
        (lambda (folder)
          (check-equal? "" (application folder "insert into t values ((select max(id) + 1 from t))"))
          (let ([before (application folder settings)] [r (refusal folder)])
            (check-equal? '(lost lost) (car r))
            (for-each
              (lambda (why)
                (check-equal? 'pooled (failure-kind why))
                (check (holds? (failure-message why) " stands between Tuna and the server"))
                (check (string? (failure-detail why))))
              (cdr r))
            (check-equal? before (application folder settings))
            (check-equal? "off\n" (application folder "show default_transaction_read_only"))
            (check-equal? "" (application folder "insert into t values ((select max(id) + 1 from t))")))))))
  '("transaction" "transaction" "session" "session" "statement") '("" ", options" "" ", options" ", options"))
