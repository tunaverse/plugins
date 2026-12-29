(library (database postgres)
  (export postgres-driver settings-refusal parse-array)
  (import (chezscheme) (libpq) (database rows) (database statement) (database driver) (database settings) (database plans) (database postgres-catalogue) (database transaction))

  ;; kept is a digest of the settings the session has once it is set up.
  ;; connection is #f until there is one to give up.
  (define-record-type handle
    (nongenerative)
    (sealed #t)
    (fields opening lock (mutable connection) (mutable abandoned?) (mutable kept) (mutable about)))

  (define (prepare opening) (make-handle opening (make-mutex) #f #f #f '()))

  (define (setting settings name) (cond [(assoc name settings) => cdr] [else #f]))

  (define (starts-with? s start)
    (and (fx>= (string-length s) (string-length start)) (string=? start (substring s 0 (string-length start)))))

  ;; Rows are only read outside a save, which begins its own transaction,
  ;; so a condition of the user's that calls a function changes nothing.
  (define (reads-only? opening) (or (opening-read-only? opening) (not (eq? (opening-purpose opening) 'sql))))

  (define (session-settings opening)
    (let ([limit (opening-idle-transaction-seconds opening)])
      (append
        '(("bytea_output" . "hex") ("extra_float_digits" . "1"))
        (if (reads-only? opening) '(("default_transaction_read_only" . "on")) '())
        (if (eq? (opening-purpose opening) 'lookup) '(("lock_timeout" . "2s") ("jit" . "off")) '())
        (if limit (list (cons "idle_in_transaction_session_timeout" (format "~as" limit))) '()))))

  ;; What is set as the connection is made ends with it, and RESET goes
  ;; back to it. A SET would stay on a server connection that a pooler
  ;; lends to the application next.
  (define (options opening more)
    (apply string-append (or (setting-of (opening-settings opening) "options") "")
      (map (lambda (s) (format " -c ~a=~a" (car s) (cdr s))) (append (session-settings opening) more))))

  (define (all-settings opening more)
    (libpq-settings (cons (cons "options" (options opening more)) (remp (lambda (s) (string=? "options" (car s))) (opening-settings opening)))))

  ;; What libpq has against settings, or #f. It looks at all of them before
  ;; it goes anywhere, and here goes to a socket that is not there.
  (define (settings-refusal settings)
    (define nowhere "/nonexistent/tuna")
    (define hosts
      (let loop ([chars (string->list (or (setting-of settings "host") ""))] [hosts nowhere])
        (cond [(null? chars) hosts] [(char=? #\, (car chars)) (loop (cdr chars) (string-append hosts "," nowhere))] [else (loop (cdr chars) hosts)])))
    (guard (x [(pg-connection-error? x) (let ([text (pg-report-text (pg-error-report x))]) (if (holds-text? text nowhere) #f text))])
      (pg-connect! (make-pg-connection (libpq-settings (append (list (cons "host" hosts) (cons "passfile" nowhere)) (remp (lambda (s) (member (car s) '("host" "passfile"))) settings)))))
      #f))

  (define (close-connection! h)
    (let ([c (with-mutex (handle-lock h)
               (let ([c (handle-connection h)]) (handle-connection-set! h #f) c))])
      (when c (pg-close c))))

  (define (connected! h more)
    (close-connection! h)
    (let ([c (make-pg-connection (all-settings (handle-opening h) more))])
      (when (with-mutex (handle-lock h)
              (handle-connection-set! h c)
              (handle-abandoned? h))
        (pg-abandon! c))
      (pg-connect! c)
      c))

  (define (abandon h)
    (let ([c (with-mutex (handle-lock h) (handle-abandoned?-set! h #t) (handle-connection h))])
      (when c (pg-abandon! c))))

  (define (holds-text? text part)
    (let ([n (string-length part)])
      (let loop ([i 0]) (and (fx<= (fx+ i n) (string-length text)) (or (string=? part (substring text i (fx+ i n))) (loop (fx+ i 1)))))))

  (define (random-mark)
    (hexadecimal (call-with-port (open-file-input-port "/dev/urandom") (lambda (p) (get-bytevector-n p 8)))))

  (define (refuse-pooler who detail)
    (raise
      (failure-of 'pooled #f
        (format "~a stands between Tuna and the server and does not keep a connection to itself or its settings. Browsing needs both: connect to the server's own address, or to a port of the pooler's that gives each client a connection of its own." who)
        detail #f #f)))

  ;; A server goes on with a statement whose client has gone until it has
  ;; something to send it, unless told to look, and on a system where it
  ;; cannot look it refuses to be told.
  (define look-for-client "client_connection_check_interval")

  (define (connect-with-mark! h mark)
    (define (try more)
      (guard (x [(and (pg-connection-error? x) (refused-options x))
                 => (lambda (text) (refuse-pooler (if (holds-text? text "startup parameter") "PgBouncer" "A connection pooler") text))]
                [(and (pg-connection-error? x) (assoc look-for-client more) (holds-text? (pg-report-text (pg-error-report x)) look-for-client))
                 (try (remp (lambda (s) (string=? look-for-client (car s))) more))])
        (values (connected! h more) more)))
    (define (refused-options x)
      (let* ([r (pg-error-report x)] [text (pg-report-text r)])
        (and (or (equal? "08P01" (pg-report-sqlstate r)) (holds-text? text "unsupported startup parameter")
                 (and (equal? "0A000" (pg-report-sqlstate r)) (holds-text? text "option")))
             text)))
    (let-values ([(c more) (try (list (cons "tuna.session" mark) (cons look-for-client "5s")))])
      (let ([style (or (pg-server-setting c "DateStyle") "ISO")])
        (if (starts-with? style "ISO")
            c
            ;; The order in which a date is typed stays the server's, which
            ;; only the server knows.
            (let ([order (let loop ([i (string-length style)])
                           (if (or (fx= i 0) (char=? #\space (string-ref style (fx- i 1)))) (substring style i (string-length style)) (loop (fx- i 1))))])
              (connected! h (cons (cons "DateStyle" (string-append "ISO," order)) more)))))))

  ;; SET ROLE and SET SESSION AUTHORIZATION are not listed with the
  ;; settings.
  (define kept-sql
    "select md5(concat_ws(chr(10), session_user, current_user, string_agg(name || '=' || setting, chr(10) order by name))) from pg_settings where source = 'session'")

  ;; Asked twice, since a pooler could answer once from a server connection
  ;; that is as it should be. The mark is of this connection alone.
  (define (check-kept-apart c opening mark)
    (define (ask) (pg-row c "select pg_backend_pid(), current_setting('tuna.session', true), current_setting('default_transaction_read_only')"))
    (define mode (pg-server-setting c "pgbouncer.pool_mode"))
    (when (member mode '("transaction" "statement")) (refuse-pooler "PgBouncer" (format "pgbouncer.pool_mode is ~a" mode)))
    (let ([first (ask)] [second (ask)])
      (for-each
        (lambda (answer)
          (unless (and (equal? mark (vector-ref answer 1)) (or (not (reads-only? opening)) (equal? "on" (vector-ref answer 2)))
                       (equal? (vector-ref first 0) (vector-ref answer 0)))
            (refuse-pooler (if mode "PgBouncer" "A connection pooler") "the settings sent while connecting do not hold")))
        (list first second))
      (vector-ref first 0)))

  ;; Of the user's own SQL, whose rows can be of any size; the library
  ;; holds a page of them more than once.
  (define rows-per-page 10)

  (define (connect! h)
    (let* ([mark (random-mark)] [c (connect-with-mark! h mark)] [process (check-kept-apart c (handle-opening h) mark)] [settings (pg-connection-settings c)])
      ;; A database without an encoding holds bytes of any kind, and asked
      ;; for UTF-8 its server fails a whole result for one value that is not.
      ;; libpq sends its own choice while connecting.
      (when (equal? "SQL_ASCII" (pg-server-setting c "server_encoding"))
        (pg-execute c "set client_encoding = 'SQL_ASCII'"))
      (when (eq? 'sql (opening-purpose (handle-opening h))) (pg-set-rows-per-page! c rows-per-page))
      (handle-kept-set! h (pg-value c kept-sql))
      (handle-about-set! h
        (list (cons 'version (pg-server-setting c "server_version")) (cons 'process process) (cons 'host (setting settings "host"))
              (cons 'port (setting settings "port")) (cons 'user (setting settings "user")) (cons 'database (setting settings "dbname"))
              (cons 'encrypted? (pg-encrypted? c)) (cons 'verification (pg-server-verification c))))))

  (define (open-connection h) (or (handle-connection h) (raise (failure-of 'lost #f "the connection was closed" #f #f #f))))

  (define (kind-of code)
    (cond
      [(not code) 'other]
      [(assoc code '(("57014" . interrupted) ("55P03" . locked) ("40P01" . locked) ("42501" . denied) ("25006" . read-only) ("42P01" . missing)
                     ("42703" . missing) ("3F000" . missing)))
       => cdr]
      [else 'other]))

  ;; libpq's own words about a connection go on with advice on lines of
  ;; their own.
  (define (first-line text)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length text)) (values text #f)]
        [(char=? #\newline (string-ref text i)) (values (substring text 0 i) (substring text (fx+ i 1) (string-length text)))]
        [else (loop (fx+ i 1))])))

  (define (report->failure kind r)
    (let-values ([(message rest) (if (memq kind '(lost password)) (first-line (pg-report-text r)) (values (pg-report-text r) #f))])
      (failure-of kind (pg-report-sqlstate r) message (or (pg-report-detail r) rest) (pg-report-hint r) (pg-report-offset r) (pg-report-context r))))

  (define (failure-from c)
    (cond
      [(pg-error? c)
       (let ([r (pg-error-report c)])
         (report->failure (cond [(pg-password-error? c) 'password] [(pg-connection-error? c) 'lost] [else (kind-of (pg-report-sqlstate r))]) r))]
      [(and (assertion-violation? c) (who-condition? c) (eq? (condition-who c) 'pg-query-pages))
       (failure-of 'other #f (condition-text c) #f #f #f)]
      [else #f]))

  (define bytea 17)

  (define (column-origin-of c) (and (pg-column-table c) (cons (pg-column-table c) (pg-column-table-column c))))

  (define (columns-of result)
    (vector-map (lambda (c) (make-column (pg-column-name c) (pg-column-type c) (pg-column-modifier c) (column-origin-of c))) (pg-result-columns result)))

  (define (add-rows! b columns result)
    (let ([width (vector-length columns)])
      (do ([row 0 (fx+ row 1)]) ((fx= row (pg-result-row-count result)))
        (do ([i 0 (fx+ i 1)]) ((fx= i width))
          (let ([bytes (pg-result-bytes result row i)])
            (cond
              [(not bytes) (builder-add-null! b)]
              [(eqv? bytea (column-type (vector-ref columns i))) (builder-add-blob! b (pg-bytea->bytevector (utf8->string bytes)))]
              [else (builder-add-text! b bytes)]))))))

  (define rows-per-run 200)
  (define bytes-per-run 4000000)

  (define (size-of result)
    (let ([width (vector-length (pg-result-columns result))])
      (let row-size ([row 0] [size 0])
        (if (fx= row (pg-result-row-count result))
            size
            (row-size (fx+ row 1)
              (let cell-size ([i 0] [size size])
                (if (fx= i width) size (cell-size (fx+ i 1) (fx+ size (let ([bytes (pg-result-bytes result row i)]) (if bytes (bytevector-length bytes) 0)))))))))))

  (define (run-statement c sql arguments receive notice)
    (define count #f)
    (define columns #f)
    (define run #f)
    (define rows 0)
    (define (hand-over!)
      (let ([gathered (builder-rows run)])
        (set! run #f)
        (set! rows 0)
        (let ([wanted (receive gathered)])
          (when (procedure? wanted) (set! count wanted))
          (and wanted #t))))
    (define (receive-page page)
      (cond
        [count (count (pg-result-row-count page) (size-of page))]
        [else
         (unless columns (set! columns (columns-of page)))
         (unless run (set! run (make-rows-builder columns)))
         (add-rows! run columns page)
         (set! rows (fx+ rows (pg-result-row-count page)))
         (or (and (fx< rows rows-per-run) (fx< (builder-size run) bytes-per-run)) (hand-over!))]))
    (pg-set-notice-procedure! c
      (lambda (r) (notice (list (pg-report-severity r) (pg-report-text r) (pg-report-detail r) (pg-report-hint r)))))
    (let ([tag (apply pg-query-pages receive-page c sql arguments)])
      (pg-set-notice-procedure! c #f)
      (when (and tag run) (hand-over!))
      (if tag
          (make-outcome tag (and (member (first-word postgres-dialect tag) '("insert" "update" "delete" "merge")) (pg-tag-row-count tag)) #f #f)
          (make-outcome #f #f #t #f))))

  (define (run h sql arguments receive notice)
    (run-statement (open-connection h) sql arguments receive notice))

  ;; Until ended? holds: an interrupt meant for the statement can come late
  ;; and end what is to take it back.
  (define (take-back! ended? thunk)
    (unless (ended?)
      (guard (x [(pg-interrupt-error? x) (void)]) (thunk))
      (take-back! ended? thunk)))

  ;; The extended protocol, which arguments are sent by, refuses a second
  ;; statement in the text, and the rollback undoes what a SET in it did. A
  ;; transaction in which something was read cannot be turned into one that
  ;; writes, which the statement could do as the first in it; what is
  ;; rolled back anyway need not be guarded so.
  (define (in-read-only-transaction c run keep?)
    (define (idle?) (eq? (pg-transaction-status c) 'idle))
    (define (roll-back!) (take-back! idle? (lambda () (pg-rollback c))))
    (let ([o (guard (x [(not (connection-gone? x)) (roll-back!) (raise x)])
               (pg-begin c (pg-transaction-options read-only))
               (when keep? (pg-execute c "select 1"))
               (run))])
      (if (and keep? (eq? 'open (pg-transaction-status c))) (take-back! idle? (lambda () (pg-commit c))) (roll-back!))
      o))

  ;; Released, the savepoint leaves the transaction able to write again.
  (define (after-read-only-savepoint c run keep?)
    (define over? #f)
    (define (roll-back!)
      (take-back! (lambda () over?)
        (lambda ()
          (pg-execute c "rollback to savepoint tuna_read_only")
          (pg-execute c "release savepoint tuna_read_only")
          (set! over? #t))))
    (pg-execute c "savepoint tuna_read_only")
    (let ([o (guard (x [(not (connection-gone? x)) (roll-back!) (raise x)])
               (pg-execute c "set local transaction_read_only = on")
               (run))])
      (if (and keep? (eq? 'open (pg-transaction-status c))) (pg-execute c "release savepoint tuna_read_only") (roll-back!))
      o))

  (define (connection-gone? x) (or (pg-connection-error? x) (and (failure? x) (eq? (failure-kind x) 'lost))))

  ;; Refused only since a transaction is open around it: VACUUM and its
  ;; like, and a procedure that commits.
  (define (transaction-in-the-way? x) (and (failure? x) (member (failure-code x) '("25001" "2D000")) #t))

  ;; A failed transaction takes nothing but its end.
  (define (read-only h sql run keep?)
    (define c (open-connection h))
    (define about-transaction? (statement-part sql 'postgres))
    (define (undone o)
      (make-outcome (outcome-tag o) (outcome-count o) (outcome-stopped? o)
        (not (or keep? (outcome-stopped? o) (member (first-word postgres-dialect (outcome-tag o)) '("select" "show" "explain"))))))
    (case (pg-transaction-status c)
      [(idle)
       (if (and keep? about-transaction?)
           (run)
           (guard (x [(transaction-in-the-way? x)
                      (raise (failure-of 'read-only (failure-code x) (failure-message x) (failure-detail x) (failure-hint x) (failure-offset x) (failure-context x)))])
             (undone (in-read-only-transaction c run keep?))))]
      [(open) (if about-transaction? (run) (undone (after-read-only-savepoint c run keep?)))]
      [else (run)]))

  ;; What is asked beside the user's statements must not fail his
  ;; transaction. tidy takes back what a rollback does not. An interrupt is
  ;; repeated until the request ends, so it can reach the taking back too.
  (define apart
    (case-lambda
      [(c thunk) (apart c thunk (lambda () (void)))]
      [(c thunk tidy)
       (define open? (eq? 'open (pg-transaction-status c)))
       (define over? #f)
       (define (undo!)
         (take-back! (lambda () over?)
           (lambda ()
             (when open? (pg-execute c "rollback to savepoint tuna_apart"))
             (tidy)
             (when open? (pg-execute c "release savepoint tuna_apart"))
             (set! over? #t))))
       (when open? (pg-execute c "savepoint tuna_apart"))
       (let ([result (guard (x [(not (connection-gone? x)) (undo!) (raise x)]) (thunk))])
         (undo!)
         result)]))

  (define prepare-words "prepare tuna_statement as ")

  ;; Only a query or a change of rows can be prepared by name, and only
  ;; those have parameters. What is prepared outlives the transaction, and
  ;; its name would be taken the next time.
  (define (parameter-types h sql count)
    (define c (open-connection h))
    (define prepared? #f)
    (define (forget!)
      (when prepared? (pg-execute c "deallocate tuna_statement") (set! prepared? #f)))
    (define (failure-of-prepare x)
      (let ([r (pg-error-report x)] [offset (pg-error-offset x)])
        (failure-of (kind-of (pg-report-sqlstate r)) (pg-report-sqlstate r) (pg-report-text r) (pg-report-detail r) (pg-report-hint r)
          (and offset (fxmax 0 (fx- offset (string-length prepare-words)))) (pg-report-context r))))
    (if (eq? 'failed (pg-transaction-status c))
        (make-list count #f)
        (apart c
          (lambda ()
            (guard (x [(and (pg-error? x) (not (pg-connection-error? x)) (not (pg-interrupt-error? x))) (raise (failure-of-prepare x))])
              (pg-execute c (string-append prepare-words sql)))
            (set! prepared? #t)
            (map (lambda (row) (vector-ref row 0))
              (pg-rows c "select format_type(t, null) from pg_prepared_statements, unnest(parameter_types) with ordinality as p (t, n) where name = 'tuna_statement' order by n")))
          forget!)))

  (define (touched h sql arguments)
    (define c (open-connection h))
    (guard (x [(and (pg-error? x) (not (pg-connection-error? x)) (not (pg-interrupt-error? x))) '()])
      (if (eq? 'failed (pg-transaction-status c))
          '()
          (map (lambda (t) (apply make-touched t))
            (plan-touches
              (read-postgres-plan
                (map (lambda (row) (vector-ref row 0))
                  (apart c (lambda () (apply pg-rows c (string-append "explain (verbose) " sql) arguments))))))))))

  ;; Reads what the server sent unasked, which is how the end of the
  ;; connection arrives, and its reason as a notice before it.
  (define (check h)
    (let ([c (open-connection h)] [said #f])
      (pg-set-notice-procedure! c (lambda (r) (set! said r)))
      (guard (x [(and said (pg-connection-error? x)) (raise (report->failure 'lost said))])
        (pg-wait-notification c 0)
        #f)))

  (define holds-sql
    (string-append
      "select (" kept-sql ") is distinct from $1::text"
      " or exists (select from pg_class where relnamespace = pg_my_temp_schema())"
      " or exists (select from pg_prepared_statements) or exists (select from pg_cursors where name <> '')"
      " or exists (select from pg_listening_channels())"
      " or exists (select from pg_locks where locktype = 'advisory' and pid = pg_backend_pid())"))

  (define (holds? h) (string=? "t" (pg-value (open-connection h) holds-sql (handle-kept h))))

  (define postgres-driver
    (make-driver 'postgres postgres-dialect prepare connect!
      close-connection! abandon
      (lambda (h) (let ([c (handle-connection h)]) (and c (pg-interrupt c))))
      failure-from run read-only check (lambda (h) (void))
      (lambda (h) (pg-transaction-status (open-connection h)))
      (lambda (h) #f)
      holds? handle-about postgres-catalogue parameter-types touched (lambda (h proc) (void)))))
