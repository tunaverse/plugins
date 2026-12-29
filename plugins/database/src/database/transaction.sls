(library (database transaction)
  (export make-transaction transaction? transaction-state transaction-state-set! transaction-count transaction-savepoints
          transaction-undoable transaction-taken-back transaction-taken-back? transaction-standing transaction-statements
          transaction-take-back! transaction-commit transaction-commit-set! transaction-lose!
          transaction-ticket transaction-ticket-set! transaction-asked transaction-asked-set!
          make-attempt attempt-sent? attempt-sent?-set! attempt-ticket attempt-ticket-set!
          transaction-after statement-part)
  (import (chezscheme) (only (sql scanner) scan-tokens significant-token? token-type token-text token-word))

  ;; state is open, or failed while the server takes nothing but its end;
  ;; then committed, undone, prepared for a COMMIT PREPARED, unsure while
  ;; the server is asked whether it was committed, or unknown where that
  ;; cannot be told. log has the statements in it and the names of its
  ;; savepoints, the last first; taken-back those undone while it went on;
  ;; undoable the one that can be undone alone, or #f; commit the attempt to
  ;; commit it; ticket what the server can be asked by once its connection is
  ;; lost, set on the session's thread, unreadable where that failed, or #f
  ;; while it has written nothing; and asked what came of asking: #f, asking,
  ;; running, or a condition.
  (define-record-type transaction
    (sealed #t)
    (fields (mutable state) (mutable log) (mutable taken-back) (mutable undoable) (mutable commit) (mutable ticket) (mutable asked))
    (protocol (lambda (new) (lambda () (new 'open '() '() #f #f #f #f)))))

  ;; sent? is whether COMMIT itself was on its way, and ticket what the
  ;; server can be asked by afterwards. Both are set on the session's
  ;; thread.
  (define-record-type attempt
    (sealed #t)
    (fields (mutable sent?) (mutable ticket))
    (protocol (lambda (new) (lambda () (new #f #f)))))

  (define (transaction-statements t) (reverse (remp string? (transaction-log t))))
  (define (transaction-count t) (length (transaction-statements t)))
  (define (transaction-savepoints t) (filter string? (transaction-log t)))

  (define (transaction-taken-back? t s) (and (memq s (transaction-taken-back t)) #t))

  (define (transaction-standing t s)
    (cond
      [(transaction-taken-back? t s) 'undone]
      [(eq? 'failed (transaction-state t)) 'open]
      [else (transaction-state t)]))

  ;; Undoes what the log has before rest, which is its tail.
  (define (return-to! t rest)
    (let loop ([log (transaction-log t)])
      (unless (eq? log rest)
        (unless (string? (car log)) (transaction-taken-back-set! t (cons (car log) (transaction-taken-back t))))
        (loop (cdr log))))
    (transaction-log-set! t rest))

  ;; Returns the statement that was undone alone.
  (define (transaction-take-back! t)
    (let ([s (transaction-undoable t)])
      (return-to! t (cdr (memq s (transaction-log t))))
      (transaction-undoable-set! t #f)
      s))

  ;; Its connection is gone, by itself where lost?, and else because it was
  ;; ended here. Only the server knows what came of one whose COMMIT was on
  ;; its way, and it alone is believed about one that wrote and was lost.
  (define (transaction-lose! t lost?)
    (let ([commit (transaction-commit t)] [ticket (transaction-ticket t)])
      (transaction-state-set! t
        (cond
          [(and commit (attempt-sent? commit)) 'unsure]
          [(and lost? (eq? ticket 'unreadable)) 'unknown]
          [(and lost? ticket) 'unsure]
          [else 'undone]))))

  ;; The transaction that is open once a statement has been answered, or
  ;; #f. t is the one before it, and part the statement's part in it. done?
  ;; is whether it did what it says, tag the server's word for that, state
  ;; the connection's afterwards, and undoable? whether the statement can
  ;; be undone alone.
  (define (transaction-after t s part done? tag state undoable?)
    (define kind (and done? part (car part)))
    (define (end! what) (transaction-state-set! t what) (transaction-undoable-set! t #f) #f)
    (define left
      (and t
           (case kind
             [(commit) (end! (if (equal? "ROLLBACK" tag) 'undone 'committed))]
             [(rollback) (end! 'undone)]
             [(prepare) (end! 'prepared)]
             [else
              (cond
                ;; SQLite commits as the savepoint is released that began
                ;; the transaction.
                [(eq? 'idle state) (end! (if (eq? 'release kind) 'committed 'undone))]
                [else t])])))
    (cond
      [(eq? 'idle state)
       ;; It was in it all the same.
       (when (and t (not part)) (transaction-log-set! t (cons s (transaction-log t))))
       #f]
      [else
       (let ([now (or left (make-transaction))])
         (transaction-state-set! now state)
         (transaction-undoable-set! now #f)
         (case kind
           [(savepoint) (transaction-log-set! now (cons (cdr part) (transaction-log now)))]
           [(release) (transaction-log-set! now (without-savepoint (transaction-log now) (cdr part)))]
           [(return) (let ([rest (member (cdr part) (transaction-log now))]) (when rest (return-to! now rest)))]
           [else
            (unless part
              (transaction-log-set! now (cons s (transaction-log now)))
              (when undoable? (transaction-undoable-set! now s)))])
         now)]))

  ;; Without the last savepoint of the name and those after it.
  (define (without-savepoint log name)
    (let ([rest (member name log)])
      (if rest
          (let loop ([log log]) (if (eq? log rest) (cdr rest) (if (string? (car log)) (loop (cdr log)) (cons (car log) (loop (cdr log))))))
          log)))

  ;; What a statement has to do with the transaction around it: a pair of
  ;; begin, commit, rollback, prepare, set, savepoint, release or return
  ;; and the savepoint's name, or #f for a statement that is only in one.
  (define (statement-part sql dialect)
    (let ([tokens (filter significant-token? (scan-tokens sql dialect))])
      (define (word tokens) (and (pair? tokens) (token-word sql (car tokens))))
      (define (skip tokens . words) (if (and (pair? tokens) (member (word tokens) words)) (apply skip (cdr tokens) words) tokens))
      (define (named kind tokens) (if (pair? tokens) (cons kind (savepoint-name (token-text sql (car tokens)))) (list kind)))
      (let ([first (word tokens)] [rest (if (pair? tokens) (cdr tokens) '())])
        (cond
          [(not first) #f]
          [(member first '("begin" "start")) '(begin)]
          [(member first '("commit" "end")) (if (equal? "prepared" (word rest)) #f '(commit))]
          [(member first '("rollback" "abort"))
           (let ([rest (skip rest "work" "transaction")])
             (cond
               [(equal? "prepared" (word rest)) #f]
               [(equal? "to" (word rest)) (named 'return (skip (cdr rest) "savepoint"))]
               [else '(rollback)]))]
          [(string=? first "savepoint") (named 'savepoint rest)]
          [(string=? first "release") (named 'release (skip rest "savepoint"))]
          [(and (string=? first "prepare") (equal? "transaction" (word rest))) '(prepare)]
          [(and (string=? first "set") (equal? "transaction" (word rest))) '(set)]
          [else #f]))))

  ;; Neither database tells A from a, but for PostgreSQL in quotes.
  (define (savepoint-name text)
    (if (and (fx> (string-length text) 1) (char=? #\" (string-ref text 0)))
        (substring text 1 (fx- (string-length text) 1))
        (string-downcase text))))
