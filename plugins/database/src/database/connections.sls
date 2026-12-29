#!tuna
(plugin (database connections))
(import (ask) (database driver) (database postgres) (database sqlite)
        (database session) (database definitions) (database passwords) (database reach) (database settings))

(define %self (current-owner))

;; What the connections to one server's databases share. tried? is whether
;; its definition is not saved, login the password in use, or #f; tunnel is
;; where ssh was asked to lead with what it opened, or #f; turn is the
;; task that is getting ready to connect, and waiting the ones after it.
(define-record-type %server
  (sealed #t)
  (fields definition tried? (mutable login) (mutable tunnel) (mutable turn) (mutable waiting)))

;; database is one of the server's other databases, or #f for the
;; definition's own. more holds the sessions beside the first two.
(define-record-type (%connection %make-connection connection?)
  (sealed #t)
  (fields server database (mutable read-only?) (mutable rows) (mutable lookups) (mutable more)))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %server)
      (lambda (server port write) (fprintf port "#<database server ~a>" (database/definitions:name (%server-definition server)))))
    (record-writer (record-type-descriptor %connection)
      (lambda (c port write) (fprintf port "#<database connection ~a>" (name c))))
    (values)))

(define %open '())

(define (%check who c) (unless (connection? c) (assertion-violation who "not a connection" c)))

(define (%definition c) (%server-definition (%connection-server c)))

(define (definition c) (%check 'database/connections:definition c) (%definition c))
(define (database c) (%check 'database/connections:database c) (%connection-database c))
(define (rows c) (%check 'database/connections:rows c) (%connection-rows c))
(define (lookups c) (%check 'database/connections:lookups c) (%connection-lookups c))
(define (read-only? c) (%check 'database/connections:read-only? c) (%connection-read-only? c))

(define (name c)
  (%check 'database/connections:name c)
  (let ([own (database/definitions:name (%definition c))])
    (if (%connection-database c) (string-append own "/" (%connection-database c)) own)))

(define (all) (reverse %open))

(define (sessions c)
  (%check 'database/connections:sessions c)
  (cons* (%connection-rows c) (%connection-lookups c) (%connection-more c)))

(define (of session) (find (lambda (c) (memq session (sessions c))) %open))

(define (state c)
  (%check 'database/connections:state c)
  (let ([states (map database/session:state (list (%connection-rows c) (%connection-lookups c)))])
    (or (find (lambda (s) (memq s states)) '(lost connecting busy ready)) 'closed)))

;;; Getting ready to connect

(define (%leave! server task)
  (cond
    [(eq? task (%server-turn server))
     (let ([waiting (%server-waiting server)])
       (%server-turn-set! server #f)
       (when (pair? waiting)
         (%server-waiting-set! server (cdr waiting))
         (%server-turn-set! server (caar waiting))
         ((cdar waiting) void)))]
    [else (%server-waiting-set! server (remp (lambda (w) (eq? task (car w))) (%server-waiting server)))]))

;; Two sessions that connect at once ask for one password and start one ssh.
(define (%in-turn server thunk)
  (let ([task (current-task)])
    (dynamic-wind
      void
      (lambda ()
        (if (%server-turn server)
            (suspend (lambda (resume) (%server-waiting-set! server (append (%server-waiting server) (list (cons task resume))))))
            (%server-turn-set! server task))
        (thunk))
      (lambda () (unless (memq (task-state task) '(paused woken)) (%leave! server task))))))

(define (%ask-password server settings)
  (let* ([d (%server-definition server)] [user (setting-of settings "user")] [port (setting-of settings "port")])
    (ask:password
      (format "Password for ~a~a~a~a: " (if user (string-append user " at ") "") (database/definitions:place-text settings (database/definitions:reach d))
        (if (member port '(#f "5432")) "" (string-append " port " port))
        (if (%server-tried? server) "" (string-append ", " (database/definitions:name d)))))))

;; refused is the password the server did not take, #f when it wanted one
;; and got none, or none when this is the first try. Another session may
;; have asked meanwhile.
;; settings are read once for each opening, so that what is asked about is
;; where the answer goes.
(define (%password! server settings refused)
  (let* ([d (%server-definition server)] [identity (server-identity settings (database/definitions:reach d))]
         [known (let ([l (%server-login server)]) (and l (database/definitions:password-for l identity)))]
         ;; A name that is not saved is any server's.
         [kept? (and (eq? (database/definitions:password d) 'kept) (not (%server-tried? server)))])
    (define (use! password) (%server-login-set! server (database/definitions:login identity password)) password)
    (define (ask!)
      (let ([password (%ask-password server settings)])
        (when kept? (database/definitions:keep-password! d identity password))
        (use! password)))
    (cond
      [(and known (not (equal? known refused))) known]
      [(not (eq? refused 'none)) (ask!)]
      [(and kept? (database/definitions:kept-password d identity)) => use!]
      ;; As psql does without one: a server may want none, or not be there.
      [else #f])))

(define (%put settings name value) (cons (cons name value) (remp (lambda (s) (string=? name (car s))) settings)))

;; Whether a host is the computer it is named on, where nothing between
;; the two can listen.
(define (itself? host)
  (or (local-sockets? host) (member host '("localhost" "::1"))
      (and (fx> (string-length host) 4) (string=? "127." (substring host 0 4)) (for-all (lambda (c) (or (char<=? #\0 c #\9) (char=? c #\.))) (string->list host)))))

;; libpq asks .pgpass for the host it is given, so a container keeps its name
;; beside its address.
(define (%reached! server settings)
  (define (setting name default) (or (setting-of settings name) default))
  (let ([reach (database/definitions:reach (%server-definition server))])
    (cond
      [(eq? reach 'direct) settings]
      [(eq? (car reach) 'ssh)
       (let* ([target (cons (setting "host" "localhost") (setting "port" "5432"))] [had (%server-tunnel server)])
         ;; libpq encrypts nothing over the socket ssh makes here, and
         ;; says nothing of it.
         (when (and (member (setting "sslmode" "") '("require" "verify-ca" "verify-full")) (not (itself? (car target))))
           (%refuse "Encryption cannot be required through SSH: from ~a on, the connection to ~a would not be encrypted" (cadr reach) (car target)))
         (unless (and had (equal? target (car had)) (database/reach:tunnel-open? (cdr had)))
           (when had (%server-tunnel-set! server #f) (database/reach:close-tunnel! (cdr had)))
           (%server-tunnel-set! server (cons target (database/reach:open-tunnel (cadr reach) (car target) (cdr target)))))
         (%put settings "host" (database/reach:tunnel-host (cdr (%server-tunnel server)))))]
      [else (%put (%put settings "hostaddr" (database/reach:container-address (cadr reach))) "host" (cadr reach))])))

;; A definition asks .pgpass where it says so, for the server it names. The
;; socket ssh makes is none of its names, but for a line that takes any.
(define (%from-pgpass d settings)
  (define (setting name default) (or (setting-of settings name) default))
  (define nowhere "/dev/null/none")
  (let ([file (setting-of settings "passfile")] [reach (database/definitions:reach d)] [user (setting "user" (or (getenv "USER") ""))])
    (cond
      [(not (or file (eq? 'file (database/definitions:password d)))) (values nowhere #f)]
      [(and (pair? reach) (eq? 'ssh (car reach)))
       (values nowhere (database/passwords:in-pgpass file (setting "host" "localhost") (setting "port" "5432") (setting "dbname" user) user))]
      [else (values (or file "") #f)])))

(define (%refuse message . arguments) (raise (failure-of 'lost #f (apply format message arguments) #f #f #f)))

(define (%settings d)
  (guard (c [(and (message-condition? c) (not (cancelled? c))) (%refuse "~a" (condition-text c))])
    (check-environment)
    (connection-settings (database/definitions:settings d))))

;; Ten minutes without a statement ends a transaction left open on
;; production, whose locks can stop the application.
(define %production-limit 600)

;; Seconds, or #f: a file's transaction is ended by nobody.
(define (idle-limit c)
  (%check 'database/connections:idle-limit c)
  (let ([d (%definition c)])
    (and (eq? (database/definitions:kind d) 'postgres) (eq? (database/definitions:environment d) 'production) %production-limit)))

(define (%opener c purpose)
  (let ([server (%connection-server c)] [d (%definition c)] [tried 'none])
    (lambda (failure)
      (if (eq? (database/definitions:kind d) 'sqlite)
          (make-opening (database/definitions:settings d) purpose (%connection-read-only? c) #f)
          (%in-turn server
            (lambda ()
              (define given (%settings d))
              (define settings (if (%connection-database c) (%put given "dbname" (%connection-database c)) given))
              (set! tried (%password! server settings (if failure tried 'none)))
              (let-values ([(file found) (%from-pgpass d settings)])
                (unless (or tried failure) (set! tried found))
                (let ([reached (%put (%reached! server settings) "passfile" file)])
                  (make-opening (if tried (%put reached "password" tried) reached) purpose (%connection-read-only? c)
                    (and (eq? purpose 'sql) (idle-limit c)))))))))))

(define (%driver c) (if (eq? (database/definitions:kind (%definition c)) 'sqlite) sqlite-driver postgres-driver))

(define (%new-session c purpose idle-seconds)
  (database/session:make (name c) (%driver c) (%opener c purpose) idle-seconds))

;;; Opening and closing

(define open
  (case-lambda
    [(d) (open d #f)]
    [(d database)
     (unless (database/definitions:definition? d) (assertion-violation 'database/connections:open "not a definition" d))
     (unless (or (not database) (string? database)) (assertion-violation 'database/connections:open "not a database's name" database))
     (when (and database (eq? (database/definitions:kind d) 'sqlite))
       (assertion-violation 'database/connections:open "a file holds one database" database))
     (let* ([same (filter (lambda (c) (string=? (database/definitions:name d) (database/definitions:name (%definition c)))) %open)]
            [database (and (not (equal? database (database/definitions:setting d "dbname"))) database)])
       (or (find (lambda (c) (equal? database (%connection-database c))) same)
           (let* ([server (if (pair? same) (%connection-server (car same)) (make-%server d #f #f #f #f '()))]
                  [c (%make-connection server database (eq? (database/definitions:environment (%server-definition server)) 'production) #f #f '())])
             (%connection-rows-set! c (%new-session c 'rows #f))
             (%connection-lookups-set! c (%new-session c 'lookup #f))
             (set! %open (cons c %open))
             c)))]))

(define (open-apart d login)
  (unless (database/definitions:definition? d) (assertion-violation 'database/connections:open-apart "not a definition" d))
  (unless (or (not login) (database/definitions:login? login)) (assertion-violation 'database/connections:open-apart "not a login" login))
  (let ([c (%make-connection (make-%server d #t login #f #f '()) #f #t #f #f '())])
    (%connection-rows-set! c (%new-session c 'rows #f))
    (%connection-lookups-set! c (%new-session c 'lookup #f))
    c))

(define (close-apart! c)
  (%check 'database/connections:close-apart! c)
  (for-each database/session:close! (sessions c))
  (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%close-server! c)))))
  (void))

(define %idle-seconds 300)

(define (add-session! c)
  (%check 'database/connections:add-session! c)
  (%add-session! c 'sql))

(define (%add-session! c purpose)
  ;; Nothing would close it, nor the tunnel it opens.
  (unless (memq c %open) (error 'database (string-append "Not connected to " (name c))))
  (let ([s (%new-session c purpose %idle-seconds)])
    (%connection-more-set! c (cons s (%connection-more c)))
    s))

(define (add-counting-session! c)
  (%check 'database/connections:add-counting-session! c)
  (%add-session! c 'count))

(define (close-session! c s)
  (%check 'database/connections:close-session! c)
  (unless (memq s (%connection-more c)) (assertion-violation 'database/connections:close-session! "not a session added to the connection" s))
  (%connection-more-set! c (remq s (%connection-more c)))
  (database/session:close! s))

;; What cut one session off likely cut the others, which find out only as
;; they are used. The two that browsing uses hold nothing a new one lacks.
(define (reopen! c)
  (%check 'database/connections:reopen! c)
  (for-each database/session:reopen! (sessions c))
  (for-each (lambda (s) (when (eq? 'ready (database/session:state s)) (database/session:renew! s))) (list (%connection-rows c) (%connection-lookups c))))

(define (set-read-only! c read-only?)
  (%check 'database/connections:set-read-only! c)
  (unless (eq? (and read-only? #t) (%connection-read-only? c))
    (%connection-read-only?-set! c (and read-only? #t))
    (for-each database/session:renew! (sessions c))))

(define (close! c)
  (%check 'database/connections:close! c)
  (when (memq c %open)
    (set! %open (remq c %open))
    (for-each database/session:close! (sessions c))
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (%close-server! c)))))))

(define (%close-server! c)
  (let ([server (%connection-server c)])
    (for-each database/session:wait-closed (sessions c))
    (unless (exists (lambda (other) (eq? server (%connection-server other))) %open)
      (%server-login-set! server #f)
      (when (%server-tunnel server)
        (database/reach:close-tunnel! (cdr (%server-tunnel server)))
        (%server-tunnel-set! server #f)))))

(on-exit
  (lambda ()
    (let ([left %open])
      (set! %open '())
      (for-each (lambda (c) (for-each database/session:close! (sessions c))) left)
      (for-each %close-server! left))))
