#!tuna
(plugin (database-test server))
(import (processes) (test-runner) (database driver) (database postgres) (database sqlite))

;; Distributions keep a server's programs off the PATH.
(define %folders
  (append
    (let ([path (processes:program-path "initdb")]) (if path (list (path-parent path)) '()))
    (let ([versions "/usr/lib/postgresql"])
      (if (file-directory? versions)
          (map (lambda (v) (format "~a/~a/bin" versions v)) (list-sort string>? (directory-list versions)))
          '()))
    (apply append
      (map (lambda (v) (list (format "/opt/homebrew/opt/postgresql@~a/bin" v) (format "/opt/local/lib/postgresql~a/bin" v))) '(18 17 16 15)))))

(define programs
  (or (getenv "TUNA_TEST_POSTGRES")
      (find (lambda (folder) (and (file-exists? (string-append folder "/initdb")) (file-exists? (string-append folder "/postgres")))) %folders)))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments #f (processes:options [separate-stderr #t]))])
    (unless (eqv? status 0) (error 'database-test (string-append program ": " (utf8->string errors))))
    (utf8->string output)))

(define folder (format "/tmp/tuna-database-test-~a" (get-process-id)))

(define %server #f)

(define (settings database)
  (list (cons "host" folder) (cons "port" "5432") (cons "user" "tester") (cons "dbname" database)))

;; On a socket in a folder of its own, so no port is taken. Where there is
;; no PostgreSQL the test file is skipped, and the run says so.
(define (start-postgres!)
  (unless programs (test-runner:skip-file "PostgreSQL's server programs, initdb and postgres, are not installed"))
  (unless %server
    (mkdir folder #o700)
    (run! (string-append programs "/initdb") "-D" (string-append folder "/data") "-U" "tester" "-A" "trust" "--no-sync" "-E" "UTF8" "--locale=C")
    (start-again!)))

(define (start-again!)
  (let ([resume #f])
    (suspend
      (lambda (r)
        (set! resume r)
        (set! %server
          (processes:start (string-append programs "/postgres")
            (list "-D" (string-append folder "/data") "-k" folder "-c" "listen_addresses=" "-c" "port=5432" "-c" "fsync=off"
                  "-c" "max_locks_per_transaction=256")
            (lambda (bytes end) (void))
            (lambda (status) (when resume (let ([r resume]) (set! resume #f) (r (lambda () (error 'database-test "postgres did not start"))))))
            (processes:options [separate-stderr #t] [query-on-exit #f] [environment '(("LC_ALL" . "C"))])
            (processes:line-receiver
              (lambda (line end)
                (when (and resume (string? line) (holds? line "ready to accept connections"))
                  (let ([r resume]) (set! resume #f) (r void)))))))))))

(define (holds? text part)
  (let ([n (string-length part)])
    (let loop ([i 0]) (and (<= (+ i n) (string-length text)) (or (string=? part (substring text i (+ i n))) (loop (+ i 1)))))))

(define (process) %server)

(define (stop-postgres!)
  (when %server
    (let ([server %server])
      (set! %server #f)
      (processes:signal! server (processes:signal quit))
      (test-runner:wait-until (lambda () (processes:status server))))))

(define (psql database . statements)
  (apply run! (string-append programs "/psql") "-X" "-q" "-A" "-t" "-v" "ON_ERROR_STOP=1" "-h" folder "-p" "5432" "-U" "tester" "-d" database
    (apply append (map (lambda (s) (list "-c" s)) statements))))

(define open-postgres
  (case-lambda
    [(database purpose) (open-postgres database purpose #f)]
    [(database purpose read-only?) (connected postgres-driver (settings database) purpose read-only?)]))

(define (connected-as database user)
  (connected postgres-driver (cons (cons "user" user) (remp (lambda (s) (string=? (car s) "user")) (settings database))) 'rows #f))

(define (connected driver settings purpose read-only?)
  (let ([link (make-link driver (make-opening settings purpose read-only? #f))])
    (link-connect! link)
    link))

(define open-sqlite
  (case-lambda
    [(path purpose) (open-sqlite path purpose #f)]
    [(path purpose read-only?) (connected sqlite-driver (list (cons "path" path)) purpose read-only?)]))

(define (make-sqlite! path . statements)
  (delete-file path #f)
  (close-port (open-file-output-port path))
  (let ([link (open-sqlite path 'sql)])
    (for-each (lambda (s) (link-run link s)) statements)
    (link-close! link)))

(on-exit
  (lambda ()
    (stop-postgres!)
    (when (file-directory? folder) (run! "rm" "-rf" folder))))
