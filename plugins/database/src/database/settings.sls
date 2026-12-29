;; libpq fills in what it is not given from the environment, and a connection
;; made so is a mixture nobody sees whole. So a connection is written out, and
;; libpq is told of each setting left out that it is.
(library (database settings)
  (export connection-settings libpq-settings psql-settings check-environment server-identity known-setting? secret-setting? secret-settings local-sockets? setting-of)
  (import (chezscheme) (only (database settings-text) settings-text))

  (define (refuse message . arguments) (error 'database (apply format message arguments)))

  ;; libpq 19's settings, each with its variable and what stands for its
  ;; being left out: libpq takes an empty value for one that was given, and
  ;; looks no further, but not for all, which have their default here. #f
  ;; is for what cannot be told.
  (define options
    '(("user" "PGUSER" "") ("dbname" "PGDATABASE" "") ("host" "PGHOST" "") ("hostaddr" "PGHOSTADDR" "") ("port" "PGPORT" "5432") ("passfile" "PGPASSFILE" "")
      ("sslmode" "PGSSLMODE" "prefer") ("channel_binding" "PGCHANNELBINDING" "prefer") ("sslnegotiation" "PGSSLNEGOTIATION" "postgres") ("sslcompression" "PGSSLCOMPRESSION" "0")
      ("sslcert" "PGSSLCERT" "") ("sslkey" "PGSSLKEY" "") ("sslcertmode" "PGSSLCERTMODE" "allow") ("sslrootcert" "PGSSLROOTCERT" "") ("sslcrl" "PGSSLCRL" "") ("sslcrldir" "PGSSLCRLDIR" "")
      ("sslsni" "PGSSLSNI" "1") ("sslkeylogfile" #f "") ("requirepeer" "PGREQUIREPEER" "") ("require_auth" "PGREQUIREAUTH" "password,md5,gss,sspi,scram-sha-256,oauth,none") ("min_protocol_version" "PGMINPROTOCOLVERSION" "3.0")
      ("max_protocol_version" "PGMAXPROTOCOLVERSION" "3.0") ("ssl_min_protocol_version" "PGSSLMINPROTOCOLVERSION" "TLSv1.2") ("ssl_max_protocol_version" "PGSSLMAXPROTOCOLVERSION" "")
      ("gssencmode" "PGGSSENCMODE" "disable") ("krbsrvname" "PGKRBSRVNAME" "postgres") ("gsslib" "PGGSSLIB" "") ("gssdelegation" "PGGSSDELEGATION" "0")
      ("target_session_attrs" "PGTARGETSESSIONATTRS" "any") ("load_balance_hosts" "PGLOADBALANCEHOSTS" "disable") ("options" "PGOPTIONS" "") ("application_name" "PGAPPNAME" "Tuna")
      ("fallback_application_name" #f "") ("connect_timeout" "PGCONNECT_TIMEOUT" "10") ("client_encoding" "PGCLIENTENCODING" "") ("replication" #f "")
      ;; Seconds, not the system's hours, until a dead network is noticed: the
      ;; keepalives while nothing is sent, the last while something is.
      ("keepalives" #f "1") ("keepalives_idle" #f "30") ("keepalives_interval" #f "10") ("keepalives_count" #f "3") ("tcp_user_timeout" #f "60000")
      ("oauth_issuer" #f "") ("oauth_client_id" #f "") ("oauth_scope" #f #f) ("oauth_ca_file" "PGOAUTHCAFILE" "")))

  (define secret-settings '("password" "sslpassword" "oauth_client_secret" "scram_client_key" "scram_server_key"))

  (define (known-setting? name) (or (string=? name "service") (and (assoc name options) #t)))
  (define (secret-setting? name) (and (member name secret-settings) #t))

  (define (setting-of settings name) (cond [(assoc name settings) => (lambda (s) (and (not (string=? "" (cdr s))) (cdr s)))] [else #f]))

  ;; libpq goes on to the next host of a list, so the first does not say
  ;; where it ends up.
  (define (local-sockets? hosts)
    (let loop ([chars (string->list hosts)] [start? #t])
      (or (null? chars)
          (and (or (not start?) (memv (car chars) '(#\/ #\,)))
               (loop (cdr chars) (char=? #\, (car chars)))))))

  ;;; What is given

  (define (connection-settings settings)
    ;; A service's file says what nothing here shows, and libpq goes to
    ;; hostaddr whatever host is shown.
    (when (setting-of settings "service") (refuse "A service cannot be used. Write the connection out"))
    (when (setting-of settings "hostaddr") (refuse "hostaddr cannot be used. Write the address as the host"))
    (let ([all (filter (lambda (s) (not (string=? "" (cdr s)))) settings)])
      (append all (if (and (not (assoc "sslmode" all)) (equal? "system" (setting-of all "sslrootcert"))) '(("sslmode" . "verify-full")) '()))))

  (define (psql-settings)
    (define (variable name) (let ([v (and name (getenv name))]) (and v (not (string=? v "")) v)))
    (filter cdr (map (lambda (o) (cons (car o) (variable (cadr o)))) (remp (lambda (o) (member (car o) '("hostaddr" "client_encoding"))) options))))

  ;; libpq uses these whatever it is given: the first three go into what it
  ;; sends, and it takes from the service what it cannot be told of.
  (define (check-environment)
    (for-each
      (lambda (name) (when (getenv name) (refuse "~a is set where Tuna was started, and libpq cannot be kept from using it. Start Tuna without it" name)))
      '("PGTZ" "PGDATESTYLE" "PGGEQO" "PGSERVICE")))

  ;;; What libpq is handed

  ;; An empty value is no value among libpq's arguments, but one in the text
  ;; that it takes for a database's name. That text also keeps a name with
  ;; an equals sign in it from being taken for settings.
  (define (libpq-settings settings)
    (define (left-out o)
      (cons (car o) (if (and (string=? "max_protocol_version" (car o)) (setting-of settings "min_protocol_version")) "latest" (caddr o))))
    (cons
      (cons "dbname"
        (settings-text
          (cons (cons "dbname" (or (setting-of settings "dbname") ""))
            (append (map (lambda (name) (cons name "")) '("password" "sslpassword" "oauth_client_secret"))
              (map left-out (remp (lambda (o) (or (not (caddr o)) (member (car o) '("dbname" "client_encoding")))) options))))))
      (remp (lambda (s) (or (string=? "dbname" (car s)) (string=? "" (cdr s)))) settings)))

  ;;; Whose password it is

  ;; What says neither where a password goes nor how well it is kept on the
  ;; way. Another database of a server is the same server.
  (define harmless
    '("dbname" "application_name" "fallback_application_name" "client_encoding" "connect_timeout" "keepalives" "keepalives_idle" "keepalives_interval" "keepalives_count" "tcp_user_timeout"))

  (define (server-identity settings reach)
    (cons reach
      (list-sort (lambda (a b) (string<? (car a) (car b)))
        (remp (lambda (s) (or (member (car s) harmless) (secret-setting? (car s)) (let ([o (assoc (car s) options)]) (and o (equal? (cdr s) (caddr o)))))) settings)))))
