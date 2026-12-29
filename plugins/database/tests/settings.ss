#!tuna
(import (tuna) (test) (libpq) (database settings) (database settings-text) (database-test server))

(database-test/server:start-postgres!)
(define (home name) (string-append (getenv "HOME") "/" name))

;; A service there, for libpq to find where the environment names it.
(call-with-output-file (home ".pg_service.conf")
  (lambda (p)
    ;; Every setting a service can have but for those libpq cannot be
    ;; told it has not.
    (fprintf p "[everything]\nuser=nobody\ndbname=nowhere\nhost=nowhere.invalid\nhostaddr=127.0.0.9\nport=1\npassfile=/none\nsslmode=verify-full\nchannel_binding=require\nsslnegotiation=direct\nsslcert=/none\nsslkey=/none\nsslrootcert=/none\nrequirepeer=nobody\nrequire_auth=md5\nssl_min_protocol_version=TLSv1.3\ntarget_session_attrs=standby\noptions=-c jit=off\napplication_name=other\nconnect_timeout=1\nreplication=true\npassword=hush\n")))

(define (refused thunk) (guard (c [(message-condition? c) (condition-message c)]) (thunk) #f))

(define (connected settings)
  (let ([c (make-pg-connection (libpq-settings settings))])
    (pg-connect! c)
    (let ([said (remp (lambda (s) (string=? "service" (car s))) (pg-connection-settings c))]) (pg-close c) said)))

(define written (list (cons "host" database-test/server:folder) (cons "user" "tester") (cons "dbname" "postgres")))

(test "a service and an address of its own are refused, and a certificate store of the system asks for the server's proof"
  (check-equal? "A service cannot be used. Write the connection out" (refused (lambda () (connection-settings '(("service" . "full"))))))
  (check-equal? "hostaddr cannot be used. Write the address as the host" (refused (lambda () (connection-settings '(("host" . "h") ("hostaddr" . "127.0.0.1"))))))
  (check-equal? '(("sslrootcert" . "system") ("sslmode" . "verify-full")) (connection-settings '(("sslrootcert" . "system") ("port" . "")))))

(test "only a list in which every host is a socket is all on this computer"
  (check-equal? '(#t #t #t #f #f #f #f)
    (map local-sockets? '("" "/tmp/a" "/tmp/a,,/tmp/b" "/tmp/a,db.example" ",db.example" "db.example" "/tmp/a, /tmp/b"))))

(test "settings are read back as they are written, and as libpq reads them"
  (let ([settings '(("options" . "-c a=b") ("sslcert" . "/a b/it's \\ here") ("connect_timeout" . "3") ("sslkey" . ""))])
    (check-equal? "options='-c a=b' sslcert='/a b/it\\'s \\\\ here' connect_timeout=3 sslkey=''" (settings-text settings))
    (check-equal? settings (read-settings (settings-text settings))))
  (check-equal? '(("a" . "b c") ("d" . "e f")) (read-settings "  a = 'b c'  d=e\\ f "))
  (for-each (lambda (text) (check (refused (lambda () (read-settings text))))) '("word" "a='b" "=x" "a b=c")))

(define (identity settings reach) (server-identity (connection-settings settings) reach))

(test "whatever can lead a password elsewhere or guards it less makes another server of it, and a database's name, a timeout or a default written out does not"
  (let* ([settings '(("host" . "h") ("user" . "u"))] [own (identity settings 'direct)])
    (for-each (lambda (more) (check-equal? (list more own) (list more (identity (cons more settings) 'direct))))
      '(("dbname" . "d") ("port" . "5432") ("sslmode" . "prefer") ("application_name" . "x") ("connect_timeout" . "3")))
    (for-each (lambda (more) (check-equal? (list more #f) (list more (equal? own (identity (cons more settings) 'direct)))))
      '(("host" . "g") ("port" . "5433") ("user" . "v") ("sslmode" . "disable") ("sslrootcert" . "system") ("channel_binding" . "disable") ("options" . "-c a=b")
        ("sslkeylogfile" . "/tmp/k") ("gssdelegation" . "1") ("require_auth" . "none") ("sslsni" . "0")))
    (check (not (equal? own (identity settings '(ssh "bastion")))))))

;; A variable cannot be taken away again, so the rest is under them all.
(test "a connection written out is the same whatever the environment says"
  (let ([before (connected written)])
    (check-equal? '("prefer" #f) (list (setting-of before "sslmode") (setting-of before "hostaddr")))
    (for-each putenv
      '("PGHOST" "PGHOSTADDR" "PGPORT" "PGDATABASE" "PGUSER" "PGPASSWORD" "PGPASSFILE" "PGCHANNELBINDING" "PGCONNECT_TIMEOUT" "PGOPTIONS" "PGAPPNAME" "PGSSLMODE" "PGREQUIRESSL" "PGSSLNEGOTIATION" "PGSSLCOMPRESSION" "PGSSLCERT"
        "PGSSLKEY" "PGSSLCERTMODE" "PGSSLROOTCERT" "PGSSLCRL" "PGSSLCRLDIR" "PGSSLSNI" "PGREQUIREPEER" "PGREQUIREAUTH" "PGMINPROTOCOLVERSION" "PGMAXPROTOCOLVERSION" "PGSSLMINPROTOCOLVERSION" "PGSSLMAXPROTOCOLVERSION" "PGGSSENCMODE"
        "PGKRBSRVNAME" "PGGSSLIB" "PGGSSDELEGATION" "PGTARGETSESSIONATTRS" "PGLOADBALANCEHOSTS" "PGCLIENTENCODING" "PGOAUTHCAFILE")
      '("nowhere.invalid" "127.0.0.9" "1" "nowhere" "nobody" "hush" "/none" "require" "1" "-c jit=off" "other" "verify-full" "1" "direct" "1" "/none"
        "/none" "require" "/none" "/none" "/none" "0" "nobody" "md5" "3.2" "3.2" "TLSv1.3" "TLSv1.3" "require"
        "other" "gssapi" "1" "standby" "random" "LATIN1" "/none"))
    (check (not (refused check-environment)))
    (check-equal? before (connected written))
    ;; And libpq says so where it is left to itself.
    (check-raises pg-connection-error? (pg-connect! (make-pg-connection written)))))

(test "what psql would use begins a new connection, without a password or an address beside the host"
  (let ([settings (psql-settings)])
    (check-equal? '("nowhere.invalid" #f "1" "nobody" "verify-full" #f #f) (map (lambda (name) (setting-of settings name)) '("host" "hostaddr" "port" "user" "sslmode" "password" "client_encoding")))))

(test "a service in the environment, which libpq takes from whatever it is given, is refused"
  (putenv "PGSERVICE" "everything")
  (check-equal? "PGSERVICE is set where Tuna was started, and libpq cannot be kept from using it. Start Tuna without it" (refused check-environment)))

(test "a time zone in the environment, which libpq sends whatever it is given, is refused"
  (putenv "PGTZ" "Asia/Tokyo")
  (check-equal? "PGTZ is set where Tuna was started, and libpq cannot be kept from using it. Start Tuna without it" (refused check-environment)))
