#!tuna
(import (tuna) (test) (test-runner) (timers) (options) (ask) (processes) (database driver) (database catalogue) (database pages)
        (database session) (database definitions) (database passwords) (database reach) (database connections) (database-test server))

(database-test/server:start-postgres!)
(database-test/server:psql "postgres" "create database shop" "create database shop_test" "create role app login password 'right pw'" "alter database shop owner to app")
(database-test/server:psql "shop" "create table t (id int primary key)" "insert into t values (1), (2)" "grant select on t to app")
(call-with-output-file (string-append database-test/server:folder "/data/pg_hba.conf")
  (lambda (p) (put-string p "local all app scram-sha-256\nlocal all all trust\n"))
  'truncate)
(database-test/server:psql "postgres" "select pg_reload_conf()")

(define (home name) (string-append (getenv "HOME") "/" name))

(define (settings . more) (append (database-test/server:settings "shop") more))

(define (define-connection name reach environment password . changes)
  (database/definitions:make name 'postgres
    (fold-left (lambda (all c) (cons c (remp (lambda (s) (string=? (car s) (car c))) all))) (settings) changes) reach environment password))

(define (value session sql) (database/session:call session #f (lambda (link tell) (vector-ref (car (link-query link sql)) 0))))

(define (loss session)
  (let ([ending #f])
    (database/session:start! session #f (lambda (link tell) (link-run link "select 1")) (lambda (how detail) (set! ending (list how detail))))
    (test-runner:wait-until (lambda () ending))
    (if (eq? 'lost (car ending)) (failure-message (cadr ending)) ending)))

(define (close-all!)
  (let ([left (database/connections:all)])
    (for-each database/connections:close! left)
    (for-each (lambda (c) (for-each database/session:wait-closed (database/connections:sessions c))) left)))

(test "a connection connects at its first request, with one session for rows and one for lookups"
  (let ([c (database/connections:open (define-connection "shop" 'direct #f 'file))])
    (check-equal? 'closed (database/connections:state c))
    (check-equal? "2" (value (database/connections:rows c) "select count(*) from t"))
    (check-equal? '(ready closed ready) (list (database/session:state (database/connections:rows c)) (database/session:state (database/connections:lookups c)) (database/connections:state c)))
    (check (not (equal? (value (database/connections:rows c) "select pg_backend_pid()") (value (database/connections:lookups c) "select pg_backend_pid()"))))
    (check (eq? c (database/connections:open (define-connection "shop" 'direct #f 'file))))
    (check (eq? c (database/connections:of (database/connections:lookups c))))
    (close-all!)
    (check-equal? '() (database/connections:all))))

(define (seconds thunk)
  (let ([start (current-time 'time-monotonic)])
    (thunk)
    (let ([d (time-difference (current-time 'time-monotonic) start)]) (+ (time-second d) (/ (time-nanosecond d) 1e9)))))

(test "a slow filter does not hold up a lookup, nor a session added for something long"
  (let* ([c (database/connections:open (define-connection "shop" 'direct #f 'file))] [more (database/connections:add-session! c)])
    (value (database/connections:lookups c) "select 1")
    (database/session:start! (database/connections:rows c) 'page (lambda (link tell) (link-run link "select pg_sleep(600)")) (lambda (how detail) (void)))
    (check-compare < (seconds (lambda () (check-equal? "2" (value (database/connections:lookups c) "select count(*) from t")))) 1)
    (check-equal? "2" (value more "select count(*) from t"))
    (test-runner:wait-for-value 'busy (lambda () (database/connections:state c)))
    (database/connections:close-session! c more)
    (check-equal? 2 (length (database/connections:sessions c)))
    (close-all!)))

(test "another database of the server is a connection of its own under its server's name"
  (let* ([d (define-connection "shop" 'direct #f 'file)] [c (database/connections:open d)] [other (database/connections:open d "shop_test")])
    (check (eq? c (database/connections:open d "shop")))
    (check-equal? '("shop" "shop/shop_test") (map database/connections:name (database/connections:all)))
    (check-equal? '("shop" "shop_test") (map (lambda (c) (value (database/connections:rows c) "select current_database()")) (list c other)))
    (close-all!)))

(test "a database's name is a name, whatever it looks like, and does not choose the server"
  (for-each
    (lambda (database)
      (database-test/server:run! (string-append database-test/server:programs "/createdb") "-h" database-test/server:folder "-U" "tester" "--maintenance-db=postgres" "-T" "template0" database)
      (let ([d (define-connection "shop" 'direct #f 'file)] [own (define-connection "own" 'direct #f 'file (cons "dbname" database))])
        (check-equal? (list database database)
          (map (lambda (c) (value (database/connections:rows c) "select current_database()")) (list (database/connections:open d database) (database/connections:open own))))
        (check-equal? database (cdr (assq 'database (database/session:about (database/connections:rows (car (database/connections:all))))))))
      (close-all!))
    '("a=b" "hostaddr=127.0.0.2" "host='x y' \\ it's" "postgresql:x" "with space")))

(define questions '())
(define answers '())
(options:set! ask:password-reader
  (lambda (question)
    (set! questions (append questions (list question)))
    (timers:sleep 0.05)
    (if (null? answers) (raise (make-cancelled 'quit)) (let ([a (car answers)]) (set! answers (cdr answers)) a))))

(define (asking! . given) (set! questions '()) (set! answers given))

(test "a password is asked for once for both sessions and again when it was wrong, and kept nowhere"
  (asking! "wrong" "right pw")
  (let ([c (database/connections:open (define-connection "asked" 'direct #f 'ask '("user" . "app")))] [ended 0])
    (for-each
      (lambda (s) (database/session:start! s #f (lambda (link tell) (link-run link "select 1")) (lambda (how detail) (when (eq? how 'returned) (set! ended (+ ended 1))))))
      (list (database/connections:rows c) (database/connections:lookups c)))
    (test-runner:wait-until (lambda () (= ended 2)) (lambda () (list ended questions (map database/session:why (database/connections:sessions c)))))
    (check-equal? '("Password for app at this computer, asked: " "Password for app at this computer, asked: ") questions)
    (check-equal? "app" (value (database/connections:add-session! c) "select current_user"))
    (check-equal? 2 (length questions))
    (check-equal? #f (database/definitions:kept-password (database/connections:definition c) (database/definitions:identity (database/connections:definition c))))
    (close-all!)))

(test "a question left unanswered ends connecting, and asking again starts over"
  (asking!)
  (let ([c (database/connections:open (define-connection "asked" 'direct #f 'ask '("user" . "app")))])
    (check-equal? "connecting was stopped" (loss (database/connections:rows c)))
    (check-equal? 'lost (database/connections:state c))
    (asking! "right pw")
    (database/connections:reopen! c)
    (check-equal? "app" (value (database/connections:rows c) "select current_user"))
    (close-all!)))

(test "a password kept in Tuna is used without asking, and replaced by the one given when it was refused"
  (asking! "right pw")
  (let ([d (define-connection "kept" 'direct #f 'kept '("user" . "app"))])
    (database/definitions:put! d)
    (database/passwords:keep! "kept" (database/definitions:identity d) "stale")
    (check-equal? "app" (value (database/connections:rows (database/connections:open d)) "select current_user"))
    (close-all!)
    (asking!)
    (check-equal? "app" (value (database/connections:rows (database/connections:open d)) "select current_user"))
    (check-equal? '("right pw" ()) (list (database/passwords:kept "kept" (database/definitions:identity d)) questions))
    (close-all!)
    ;; One that another definition by the name has taken the place of.
    (database/definitions:put! (define-connection "kept" 'direct #f 'kept '("user" . "tester")))
    (database/definitions:keep-password! d (database/definitions:identity d) "right pw")
    (check-equal? #f (database/passwords:kept "kept" (database/definitions:identity d)))
    (let ([d (database/definitions:named "kept")]) (database/definitions:keep-password! d (database/definitions:identity d) "tester's"))
    (check-equal? '(#f "tester's") (map (lambda (d) (database/definitions:kept-password d (database/definitions:identity d))) (list d (database/definitions:named "kept"))))
    (database/definitions:remove! d)))

(test "libpq finds the password in .pgpass, and what it lacks is asked for"
  (asking! "right pw")
  (let ([file (home "pgpass")] [d (define-connection "found" 'direct #f 'file '("user" . "app") (cons "passfile" (home "pgpass")))])
    (check-equal? "app" (value (database/connections:rows (database/connections:open d)) "select current_user"))
    (check-equal? 1 (length questions))
    (close-all!)
    (call-with-output-file file (lambda (p) (put-string p "*:*:*:app:right pw\n")))
    (chmod file #o600)
    (asking!)
    (check-equal? "app" (value (database/connections:rows (database/connections:open d)) "select current_user"))
    (check-equal? '() questions)
    (close-all!)))

(test "no password is in what a connection says of itself or why it was lost"
  (asking! "s3cret-wrong")
  (let* ([c (database/connections:open (define-connection "asked" 'direct #f 'ask '("user" . "app")))] [s (database/connections:rows c)])
    (loss s)
    (let ([said (format "~s ~s ~s" c (database/session:why s) (database/session:about s))])
      (check (not (let search ([i 0]) (and (<= (+ i 6) (string-length said)) (or (string=? "s3cret" (substring said i (+ i 6))) (search (+ i 1))))))))
    (close-all!)))

(test "production opens read-only, and its typed SQL ends an open transaction in ten minutes"
  (let* ([c (database/connections:open (define-connection "live" 'direct 'production 'file))] [sql (database/connections:add-session! c)])
    (check (database/connections:read-only? c))
    (check-equal? '("on" "10min") (list (value sql "show default_transaction_read_only") (value sql "show idle_in_transaction_session_timeout")))
    (database/connections:set-read-only! c #f)
    (check-equal? "off" (value sql "show default_transaction_read_only"))
    (check-equal? '(#f "on") (list (database/connections:read-only? c) (value (database/connections:rows c) "show default_transaction_read_only")))
    (close-all!)))

(test "a file is a connection too, and is opened so that it cannot be written once that is asked"
  (database-test/server:make-sqlite! (home "shop.db") "create table t (x)")
  (let* ([c (database/connections:open (database/definitions:make "shop.db" 'sqlite (list (cons "path" (home "shop.db"))) 'direct #f 'ask))] [s (database/connections:rows c)])
    (value s "insert into t values (1) returning x")
    (database/connections:set-read-only! c #t)
    (check-equal? 'read-only (guard (c [(failure? c) (failure-kind c)]) (value s "insert into t values (2) returning x")))
    (check-raises assertion-violation? (database/connections:open (database/connections:definition c) "other"))
    (close-all!)))

(define (script! name . lines)
  (let ([path (home (string-append "bin/" name))])
    (unless (file-directory? (home "bin")) (mkdir (home "bin")))
    (delete-file path #f)
    (call-with-output-file path (lambda (p) (for-each (lambda (line) (put-string p line) (newline p)) (cons "#!/bin/sh" lines))))
    (chmod path #o755)
    path))

(define path-before (getenv "PATH"))
(define (with-programs!) (putenv "PATH" (string-append (home "bin") ":" path-before)))

(test "a container is found by its name, by docker or podman, and what is wrong with it said"
  (script! "docker" "case \"$6\" in" "shop-db-1) echo 'true 127.0.0.1 172.19.0.4';;" "stopped) echo 'false ';;" "lonely) echo 'true ';;"
    "*) echo \"Error: No such container: $6\" >&2; exit 1;;" "esac")
  (script! "podman" "case \"$6\" in" "other) echo 'true 10.88.0.2';;" "*) echo \"Error: no such container $6\" >&2; exit 125;;" "esac")
  (with-programs!)
  (let ([said (lambda (name) (guard (c [(failure? c) (failure-message c)]) (database/reach:container-address name)))])
    (check-equal? '("127.0.0.1" "10.88.0.2" "the container stopped is not running" "the container lonely has no address this computer can reach; publish its port and connect to localhost" "docker: Error: No such container: nobody")
      (map said '("shop-db-1" "other" "stopped" "lonely" "nobody"))))
  (let ([c (database/connections:open (define-connection "contained" '(container "shop-db-1") #f 'file '("port" . "1")))])
    (check-equal? "connection to server at \"127.0.0.1\", port 1 failed: Connection refused" (loss (database/connections:rows c)))
    (close-all!)))

(test "a server that wants no password, or is not there, asks for none"
  (asking! "never")
  (let ([c (database/connections:open (define-connection "trusting" 'direct #f 'ask))] [gone (database/connections:open (define-connection "gone" 'direct #f 'ask '("host" . "/nowhere")))])
    (check-equal? "1" (value (database/connections:rows c) "select 1"))
    (check (string? (loss (database/connections:rows gone))))
    (check-equal? '() questions)
    (close-all!)))

(define (try! d)
  (let* ([c (database/connections:open-apart d #f)] [how (loss-or-value (database/connections:lookups c))])
    (database/connections:close-apart! c)
    how))

(define (loss-or-value session)
  (guard (x [(or (cancelled? x) (failure? x)) 'lost]) (value session "select current_user")))

(test "a password typed to try a connection is kept nowhere and tried on no other server"
  (let ([d (lambda more (apply define-connection "a connection being tried" 'direct #f 'kept '("user" . "app") more))])
    (asking! "right pw")
    (check-equal? "app" (try! (d)))
    (check-equal? '("Password for app at this computer: ") questions)
    (check-equal? #f (database/passwords:kept "a connection being tried" (database/definitions:identity (d))))
    (database/passwords:keep! "a connection being tried" (database/definitions:identity (d)) "right pw")
    (asking!)
    (check-equal? 'lost (try! (d)))
    (check-equal? 1 (length questions))
    (database/passwords:forget! "a connection being tried")))

(test "a kept password goes with the server it was given for"
  (let* ([d (lambda more (apply define-connection "moved" 'direct #f 'kept '("user" . "app") more))]
         [kept-after (lambda (new) (database/definitions:put! (d)) (database/passwords:keep! "moved" (database/definitions:identity (d)) "right pw") (database/definitions:put! new) (database/definitions:kept-password new (database/definitions:identity new)))])
    (check-equal? "right pw" (kept-after (d)))
    (check-equal? "right pw" (kept-after (d '("dbname" . "shop_test"))))
    (for-each (lambda (new) (check-equal? #f (kept-after new)))
      (list (d '("host" . "/elsewhere")) (d '("port" . "7482")) (d '("user" . "tester")) (d '("sslmode" . "disable"))
            (define-connection "moved" '(ssh "bastion") #f 'kept '("user" . "app"))))
    (database/definitions:remove! (database/definitions:named "moved"))))
