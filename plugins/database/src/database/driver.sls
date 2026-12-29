(library (database driver)
  (export &failure make-failure failure? failure-kind failure-code failure-detail failure-hint failure-offset
          failure-message failure-of condition-text

          make-driver driver? driver-name driver-dialect driver-catalogue
          make-opening opening-settings opening-purpose opening-read-only? opening-idle-transaction-seconds
          make-outcome outcome? outcome-tag outcome-count outcome-stopped? outcome-undone?

          make-link link? link-driver link-dialect link-connect! link-close! link-abandon!
          link-begin! link-end! link-interrupt!
          link-run link-run-read-only link-run-uncancelled link-query
          link-check! link-transaction link-holds? link-about link-purpose)
  (import (chezscheme) (database rows) (database statement))

  ;; What a server or a file answers in place of a result. kind is lost,
  ;; password, pooled, interrupted, locked, denied, read-only, missing or
  ;; other;
  ;; offset is an index into the SQL sent.
  (define-condition-type &failure &error make-failure failure?
    (kind failure-kind) (code failure-code) (detail failure-detail) (hint failure-hint) (offset failure-offset))

  (define (failure-of kind code message detail hint offset)
    (condition (make-failure kind code detail hint offset) (make-who-condition 'database) (make-message-condition message)))

  (define (failure-message c) (condition-message c))

  ;; The message of a condition someone else made, which is a format string
  ;; only where the condition says so.
  (define (condition-text c)
    (cond
      [(not (message-condition? c)) "it failed"]
      [(and (format-condition? c) (irritants-condition? c))
       (parameterize ([print-length 5]) (apply format (condition-message c) (condition-irritants c)))]
      [else (condition-message c)]))

  ;; prepare takes an opening and returns a handle without waiting, so that
  ;; whoever wants to give up while it connects has something to give up.
  ;; failure turns a condition of the library's into a &failure, or #f.
  ;; read-only takes a statement's text and a procedure that runs it.
  (define-record-type driver
    (nongenerative)
    (sealed #t)
    (fields name dialect prepare connect close abandon interrupt failure run read-only check transaction holds?
            about catalogue))

  ;; purpose is rows, lookup, count or sql.
  (define-record-type opening
    (nongenerative)
    (sealed #t)
    (fields settings purpose read-only? idle-transaction-seconds))

  ;; tag is what the server calls what it did, or #f; count the rows the
  ;; statement itself changed, without those of triggers and cascades, or #f
  ;; for one that changes no rows. undone? tells that the statement ran read-only
  ;; and what it did to the session, as SET does, was taken back.
  (define-record-type outcome
    (nongenerative)
    (sealed #t)
    (fields tag count stopped? undone?))

  ;; One connection. A request is a run of statements for one purpose, and
  ;; an interrupt ends the request it was made for and never the next one's:
  ;; it holds the statement's end back while it is under way.
  (define-record-type (link new-link link?)
    (nongenerative)
    (sealed #t)
    (fields driver handle purpose lock changed
            (mutable request) (mutable in-request?) (mutable running?) (mutable interrupting?) (mutable cancelled?)))

  (define (make-link driver opening)
    (new-link driver (failing driver (lambda () ((driver-prepare driver) opening))) (opening-purpose opening) (make-mutex) (make-condition) 0 #f #f #f #f))

  (define (link-dialect link) (driver-dialect (link-driver link)))

  (define (failing driver thunk)
    (guard (c [((driver-failure driver) c) => raise]) (thunk)))

  (define (call-driver link select . arguments)
    (failing (link-driver link) (lambda () (apply (select (link-driver link)) (link-handle link) arguments))))

  (define (link-connect! link) (call-driver link driver-connect))
  (define (link-close! link) (call-driver link driver-close))
  (define (link-abandon! link) (call-driver link driver-abandon))
  ;; Raises when the connection is gone, and otherwise tells whether another
  ;; connection has changed the data since it was asked last, where the
  ;; database can say so.
  (define (link-check! link) (call-driver link driver-check))
  (define (link-transaction link) (call-driver link driver-transaction))
  (define (link-about link) (call-driver link driver-about))

  (define (link-begin! link)
    (with-mutex (link-lock link)
      (link-request-set! link (+ (link-request link) 1))
      (link-in-request?-set! link #t)
      (link-cancelled?-set! link #f)
      (link-request link)))

  (define (link-end! link)
    (with-mutex (link-lock link)
      (link-in-request?-set! link #f)
      (condition-broadcast (link-changed link))))

  (define (call-with-statement link thunk)
    (with-mutex (link-lock link)
      (when (link-cancelled? link)
        (raise (failure-of 'interrupted #f "stopped before the statement was sent" #f #f #f)))
      (link-running?-set! link #t)
      (condition-broadcast (link-changed link)))
    (dynamic-wind
      void
      thunk
      (lambda ()
        (with-mutex (link-lock link)
          (link-running?-set! link #f)
          (let wait ()
            (when (link-interrupting? link)
              (condition-wait (link-changed link) (link-lock link))
              (wait)))))))

  (define (milliseconds->duration ms)
    (make-time 'time-duration (* (fxmod ms 1000) 1000000) (fxdiv ms 1000)))

  (define first-pause 10)
  (define longest-pause 1000)

  ;; Ends the request with this number: the statement that runs is
  ;; interrupted, and no further one is sent. A server forgets an interrupt
  ;; that reaches it before the statement does, so it is asked again, less
  ;; and less often, until the statement has ended.
  (define (link-interrupt! link request)
    (define lock (link-lock link))
    (define changed (link-changed link))
    (define (wanted?) (and (link-in-request? link) (eqv? request (link-request link))))
    (with-mutex lock
      (when (wanted?) (link-cancelled?-set! link #t)))
    (let loop ([pause first-pause])
      (when (with-mutex lock
              (let wait ()
                (cond
                  [(not (wanted?)) #f]
                  [(and (link-running? link) (not (link-interrupting? link))) (link-interrupting?-set! link #t) #t]
                  [else (condition-wait changed lock) (wait)])))
        ;; An interrupt that fails, as when the server cannot be reached,
        ;; is as if none was made: giving the connection up is what is left.
        (guard (c [(serious-condition? c) (void)])
          ((driver-interrupt (link-driver link)) (link-handle link)))
        (with-mutex lock
          (link-interrupting?-set! link #f)
          (condition-broadcast changed)
          (when (and (wanted?) (link-running? link))
            (condition-wait changed lock (milliseconds->duration pause))))
        (loop (min longest-pause (* 2 pause))))))

  (define (every-row rows) #t)
  (define (no-notice notice) (void))

  ;; receive returns #f to stop, which cancels the statement. What it wrote
  ;; may stay or not, and PostgreSQL fails an open transaction, so to keep
  ;; only some rows is no reason to stop, but for a statement that runs
  ;; read-only. It is called once with no rows for a query that has none.
  ;; notice is called with a list of a level, a text, a detail and a hint.
  (define link-run
    (case-lambda
      [(link parts) (link-run link parts every-row)]
      [(link parts receive) (link-run link parts receive no-notice)]
      [(link parts receive notice)
       (call-with-statement link (lambda () (run link parts receive notice)))]))

  ;; Runs one statement if it changes no data, and raises a failure of the
  ;; kind read-only if it would. An open transaction goes on as it was. Only
  ;; a statement that is itself about the transaction, as COMMIT is, does in
  ;; one what it says. What surrounds the statement is not interrupted with
  ;; it.
  (define link-run-read-only
    (case-lambda
      [(link parts receive) (link-run-read-only link parts receive no-notice)]
      [(link parts receive notice)
       (let-values ([(sql arguments) (statement-sql (link-dialect link) parts)])
         (call-driver link driver-read-only sql
           (lambda ()
             (call-with-statement link
               (lambda () (call-driver link driver-run sql arguments receive notice))))))]))

  ;; For what has to follow a statement that was interrupted, such as a
  ;; rollback.
  (define (link-run-uncancelled link parts) (run link parts every-row no-notice))

  (define (run link parts receive notice)
    (let-values ([(sql arguments) (statement-sql (link-dialect link) parts)])
      (call-driver link driver-run sql arguments receive notice)))

  (define (link-query link . parts)
    (let ([rows '()])
      (link-run link parts
        (lambda (some)
          (do ([i (fx- (rows-count some) 1) (fx- i 1)] [found '() (cons (rows-row some i) found)])
              ((fx< i 0) (set! rows (cons found rows))))
          #t))
      (apply append (reverse rows))))

  ;; Whether closing the connection would lose something its user made on
  ;; it: a transaction, a temporary table, a setting.
  (define (link-holds? link)
    (or (not (eq? (link-transaction link) 'idle)) (call-driver link driver-holds?)))

  ;; The settings hold the password.
  (record-writer (record-type-descriptor opening)
    (lambda (o port write) (fprintf port "#<opening ~a>" (opening-purpose o)))))
