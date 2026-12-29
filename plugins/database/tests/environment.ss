#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (database driver) (database session) (database definitions) (database passwords) (database connections)
        (database-test listener))

;; right is the server a definition names, and wrong the one that a
;; service's file and the environment lead to.
(define right (database-test/listener:listen!))
(define wrong (database-test/listener:listen!))
(define (port l) (number->string (database-test/listener:listener-port l)))
(define (home name) (string-append (getenv "HOME") "/" name))

(define (write-file! path . lines)
  (call-with-output-file path (lambda (p) (for-each (lambda (line) (put-string p line) (newline p)) lines)) 'truncate)
  (chmod path #o600))

(write-file! (home ".pg_service.conf")
  "[leads]" "host=localhost" "hostaddr=127.0.0.1" (string-append "port=" (port wrong)) "user=svc" "dbname=rev" "sslmode=disable" "password=service's")
(write-file! (home ".pgpass")
  (format "127.0.0.1:~a:rev:app:right's" (port right)) (format "box:~a:rev:app:box's" (port right)) (format "127.0.0.1:~a:rev:~a:nameless" (port right) (or (getenv "USER") "none")))
(write-file! (home "others") "*:*:*:*:the file's of PGPASSFILE")
(mkdir (home "bin"))
(write-file! (home "bin/docker") "#!/bin/sh" "echo 'true 127.0.0.1'")
(chmod (home "bin/docker") #o755)
(putenv "PATH" (string-append (home "bin") ":" (getenv "PATH")))

(define questions 0)
(options:set! ask:password-reader (lambda (question) (set! questions (+ questions 1)) (raise (make-cancelled 'quit))))

;; What came of a connection: the passwords each server was sent, how many
;; times each was asked to encrypt, and how many times the user was asked.
(define (tried settings reach password)
  (for-each database-test/listener:forget! (list right wrong))
  (set! questions 0)
  (let* ([d (database/definitions:make "tried" 'postgres settings reach #f password)] [c (begin (database/definitions:put! d) (database/connections:open d))] [ending #f])
    (when (eq? password 'kept) (database/definitions:keep-password! d (database/definitions:identity d) "kept"))
    (database/session:start! (database/connections:rows c) #f (lambda (link tell) (void)) (lambda (how detail) (set! ending detail)))
    (test-runner:wait-until (lambda () ending))
    (database/connections:close! c)
    (database/session:wait-closed (database/connections:rows c))
    (database/definitions:remove! d)
    (list (map cadr (database-test/listener:listener-got right)) (map cadr (database-test/listener:listener-got wrong))
      (< 0 (database-test/listener:listener-offered right)) (< 0 (database-test/listener:listener-offered wrong)) questions)))

(define (to . more) (append more (list (cons "host" "127.0.0.1") (cons "port" (port right)) (cons "user" "app") (cons "dbname" "rev") (cons "sslmode" "prefer"))))
(define (without name settings) (remp (lambda (s) (string=? name (car s))) settings))

(define (table)
  (for-each
    (lambda (row)
      (let-values ([(what settings reach password expected) (apply values row)])
        (check-equal? (list what password expected) (list what password (tried settings reach password)))))
    `(("written out" ,(to) direct ask (() () #t #f 1))
      ("written out" ,(to) direct file (("right's") () #t #f 1))
      ("written out" ,(to) direct kept (("kept") () #t #f 1))
      ("without encryption" ,(cons '("sslmode" . "disable") (without "sslmode" (to))) direct file (("right's") () #f #f 1))
      ("another name of the host" ,(cons '("host" . "localhost") (without "host" (to))) direct file (() () #t #f 1))
      ("another user" ,(cons '("user" . "other") (without "user" (to))) direct file (() () #t #f 1))
      ("another database" ,(cons '("dbname" . "other") (without "dbname" (to))) direct file (() () #t #f 1))
      ("with another file" ,(to (cons "passfile" (home "others"))) direct ask (("the file's of PGPASSFILE") () #t #f 1))
      ("no user" ,(without "user" (to)) direct ask (() () #t #f 1))
      ("a container" ,(without "host" (to)) (container "box") ask (() () #t #f 1))
      ("a container" ,(without "host" (to)) (container "box") file (("box's") () #t #f 1))
      ("a container" ,(without "host" (to)) (container "box") kept (("kept") () #t #f 1)))))

(test "each way of connecting sends the password it says, where it says, and encryption is asked for where it says" (table))

(define hostile
  `(("PGHOST" . "localhost") ("PGHOSTADDR" . "127.0.0.1") ("PGPORT" . ,(port wrong)) ("PGUSER" . "svc") ("PGDATABASE" . "other") ("PGPASSWORD" . "PGPASSWORD's") ("PGPASSFILE" . ,(home "others"))
    ("PGSSLMODE" . "disable") ("PGCHANNELBINDING" . "disable") ("PGREQUIREAUTH" . "none") ("PGOPTIONS" . "-c a.b=c")))

;; One at a time and then with the others, since none can be taken away.
(test "each sends the same with every variable of libpq's set"
  (for-each (lambda (v) (putenv (car v) (cdr v)) (table)) hostile))

(define (why settings)
  (for-each database-test/listener:forget! (list right wrong))
  (let ([c (database/connections:open (database/definitions:make "why" 'postgres settings 'direct #f 'ask))] [ending #f])
    (database/session:start! (database/connections:rows c) #f (lambda (link tell) (void)) (lambda (how detail) (set! ending detail)))
    (test-runner:wait-until (lambda () ending))
    (database/connections:close! c)
    (list (failure-message ending) (map database-test/listener:listener-asked (list right wrong)))))

(test "a service, an address of its own and a service in the environment are refused, and nothing is sent"
  (check-equal? '("A service cannot be used. Write the connection out" (0 0)) (why '(("service" . "leads"))))
  (check-equal? '("hostaddr cannot be used. Write the address as the host" (0 0)) (why (to '("hostaddr" . "127.0.0.1"))))
  (putenv "PGSERVICE" "leads")
  (check-equal? '("PGSERVICE is set where Tuna was started, and libpq cannot be kept from using it. Start Tuna without it" (0 0)) (why (to))))

(for-each database-test/listener:close! (list right wrong))
