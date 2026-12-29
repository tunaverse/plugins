(library (database commitment)
  (export read-ticket number-transaction ticket? was-committed)
  (import (chezscheme) (database rows) (database statement) (database driver))

  ;; What PostgreSQL knows a transaction by: its number, or #f for one that
  ;; wrote nothing, the process that ran it, when that began and when the
  ;; server did.
  (define-record-type ticket (sealed #t) (fields number process began started))

  ;; As numbers, since each session writes a time its own way.
  (define began-sql "extract(epoch from backend_start)::text")
  (define started-sql "extract(epoch from pg_postmaster_start_time())::text")

  (define (ticket-of link number-sql)
    (let ([r (car (link-query link "select " number-sql "::text, pid, " began-sql ", " started-sql " from pg_stat_activity where pid = pg_backend_pid()"))])
      (make-ticket (vector-ref r 0) (vector-ref r 1) (vector-ref r 2) (vector-ref r 3))))

  ;; Asked in the transaction, right before its COMMIT.
  (define (read-ticket link) (ticket-of link "pg_current_xact_id_if_assigned()"))

  ;; Gives the transaction its number before it writes anything, since the
  ;; answer to the statement that would give it one may never come.
  (define (number-transaction link) (ticket-of link "pg_current_xact_id()"))

  ;; Asked on another connection: committed, undone, running while the
  ;; server is still at it, or unknown. After a crash a server can give a
  ;; number to a second transaction, and a standby may lag behind, so
  ;; neither is believed.
  (define (was-committed link ticket)
    (let ([r (car (link-query link "select " started-sql ", pg_is_in_recovery()"))])
      (cond
        [(or (not (ticket-number ticket)) (not (equal? (ticket-started ticket) (vector-ref r 0))) (string=? "t" (vector-ref r 1))) 'unknown]
        [else
         (let ([status (transaction-status link (ticket-number ticket))])
           (cond
             [(equal? "committed" status) 'committed]
             [(equal? "aborted" status) 'undone]
             ;; A prepared one stays in progress until somebody ends it, and
             ;; the buffer must not be held until then.
             [(equal? "in progress" status)
              (if (prepared? link (ticket-number ticket)) 'unknown (begin (end-abandoned! link ticket) 'running))]
             [else 'unknown]))])))

  ;; #f for a number too old to be known.
  (define (transaction-status link number)
    (guard (c [(and (failure? c) (equal? "22023" (failure-code c))) #f])
      (vector-ref (car (link-query link "select pg_xact_status(" (bound number "xid8") ")")) 0)))

  (define (prepared? link number)
    (pair? (link-query link "select 1 from pg_catalog.pg_prepared_xacts where transaction = " (bound number "xid8") "::xid")))

  ;; A server that did not hear COMMIT waits for a client that is gone,
  ;; with the rows locked.
  (define (end-abandoned! link ticket)
    (link-query link "select pg_terminate_backend(pid) from pg_stat_activity where pid = " (bound (ticket-process ticket) "integer")
      " and " began-sql " = " (bound (ticket-began ticket) "text") " and backend_xid = " (bound (ticket-number ticket) "xid8") "::xid and state = 'idle in transaction'")))
