#!tuna
(plugin (database saving))
(import (timers) (database driver) (database changes) (database writing) (database session) (database definitions) (database connections))

(define-record-type not-written (sealed #t) (fields why))

(define-record-type unknown (sealed #t) (fields ticket why))

(define-record-type holder (sealed #t) (fields session blocker))

(define %first-look-seconds 1)
(define %look-seconds 1/2)

(define %states (make-weak-eq-hashtable))

(define-record-type %question (sealed #t) (fields ticket (mutable asked)))

(define (%question-of connection) (let ([s (eq-hashtable-ref %states connection #f)]) (and (%question? s) s)))

(define (under-way? connection) (eq? 'saving (eq-hashtable-ref %states connection #f)))

;; Until written has told, or the user goes on without knowing, no other save
;; begins: the same changes could be written twice.
(define (open-question connection) (let ([q (%question-of connection)]) (and q (%question-ticket q))))

(define (%postgres? connection) (eq? 'postgres (database/definitions:kind (database/connections:definition connection))))

;; receive is called once, on the main thread as the caller. The task that
;; calls this can end without ending the save, whose answer must not be lost
;; with it.
(define start!
  (case-lambda
    [(connection changes receive) (start! connection changes receive #f)]
    [(connection changes receive agreed)
  (unless (database/connections:connection? connection) (assertion-violation 'database/saving:start! "not a connection" connection))
  (unless (procedure? receive) (assertion-violation 'database/saving:start! "not a procedure" receive))
  (when (database/connections:read-only? connection)
    (raise (failure-of 'read-only #f (string-append (database/connections:name connection) " is read-only") #f #f #f)))
  ;; Begun twice, a save would add its new rows twice.
  (when (under-way? connection)
    (raise (failure-of 'other #f (string-append "Changes are being written to " (database/connections:name connection)) #f #f #f)))
  (when (open-question connection)
    (raise (failure-of 'other #f (string-append "It is not known yet whether the last changes were written to " (database/connections:name connection)) #f #f #f)))
  (let ([ticket #f] [blockers '()] [watch #f] [session (database/connections:rows connection)])
    (define (receive! answer)
      (cond
        [(unknown? answer) (eq-hashtable-set! %states connection (make-%question (unknown-ticket answer) #f))]
        [(unsure? answer) (eq-hashtable-set! %states connection (make-%question (unsure-ticket answer) #f))]
        [else (eq-hashtable-delete! %states connection)])
      (receive answer))
    (define (answer how detail)
      (when watch (timers:cancel! watch))
      (cond
        [(not (eq? how 'returned)) (receive! (if ticket (make-unknown ticket detail) (make-not-written detail)))]
        [(not (locked? (car detail))) (receive! (car detail))]
        [(%postgres? connection) (receive! (%held-by (car detail) (map (lambda (b) (%blocker->holder b connection)) blockers)))]
        [else (%open-sessions connection (lambda (sessions) (receive! (%held-by (car detail) (map (lambda (s) (make-holder s #f)) sessions)))))]))
    (let ([request (database/session:start! session #f (lambda (link tell) (save-changes link changes (lambda (t) (set! ticket t)) agreed)) answer)])
      (eq-hashtable-set! %states connection 'saving)
      (when (%postgres? connection)
        (set! watch (timers:run-after %first-look-seconds (lambda () (%look! connection (lambda (found) (set! blockers found)))) %look-seconds)))
      request))]))

(define (%held-by answer holders) (make-locked (locked-change answer) (locked-failure answer) holders))

;; found is called with those that were seen last: by the time a save has
;; given up waiting it waits for nobody.
(define (%look! connection found)
  (let ([process (assq 'process (database/session:about (database/connections:rows connection)))] [lookups (database/connections:lookups connection)])
    (when (and process (cdr process) (not (eq? 'lost (database/session:state lookups))))
      (database/session:start! lookups 'blockers
        (lambda (link tell) (read-blockers link (cdr process)))
        (lambda (how detail) (when (and (eq? how 'returned) (pair? (car detail))) (found (car detail))))))))

(define (%every-session) (apply append (map database/connections:sessions (database/connections:all))))

;; A server's number for a process is its own, so where it is must agree.
(define (%blocker->holder blocker connection)
  (define (place session) (map (lambda (what) (cond [(assq what (database/session:about session)) => cdr] [else #f])) '(host port)))
  (let ([here (place (database/connections:rows connection))])
    (make-holder
      (find (lambda (s)
              (and (equal? here (place s)) (memq (database/session:state s) '(ready busy))
                   (equal? (blocker-process blocker) (cond [(assq 'process (database/session:about s)) => cdr] [else #f]))))
        (%every-session))
      blocker)))

(define (%open-sessions connection receive)
  (define (path c) (database/definitions:setting (database/connections:definition c) "path"))
  (define others
    (remq (database/connections:rows connection)
      (apply append (map database/connections:sessions (filter (lambda (c) (equal? (path connection) (path c))) (database/connections:all))))))
  (let next ([sessions others] [found '()])
    (cond
      [(null? sessions) (receive (reverse found))]
      [(eq? 'busy (database/session:state (car sessions))) (next (cdr sessions) (cons (car sessions) found))]
      [(eq? 'ready (database/session:state (car sessions)))
       (database/session:start! (car sessions) #f
         (lambda (link tell) (link-transaction link))
         (lambda (how detail) (next (cdr sessions) (if (and (eq? how 'returned) (eq? 'open (car detail))) (cons (car sessions) found) found))))]
      [else (next (cdr sessions) found)])))

;; Whether the changes of the open question were written, as was-written
;; says, asked on a connection made since. Pauses. written and not-written
;; close the question; after running it is to be asked again.
(define (written connection)
  (let ([q (%question-of connection)])
    (unless q (assertion-violation 'database/saving:written "no question is open" connection))
    ;; go-on! must not take the question while its answer is on the way.
    (%question-asked-set! q #f)
    (let ([answer (guard (c [#t (%question-asked-set! q 'unasked) (raise c)])
                    (database/session:call (database/connections:lookups connection) #f (lambda (link tell) (was-written link (%question-ticket q)))))])
      (%question-asked-set! q answer)
      (when (and (memq answer '(written not-written)) (eq? q (%question-of connection))) (eq-hashtable-delete! %states connection))
      answer)))

;; The changes may be there already, so the user may choose this only once
;; written answered unclear, or was asked and did not answer, as with a server
;; that never comes back.
(define (go-on! connection)
  (let* ([q (%question-of connection)] [asked (and q (%question-asked q))])
    (unless q (assertion-violation 'database/saving:go-on! "no question is open" connection))
    (unless (memq asked '(unclear unasked))
      (raise (failure-of 'other #f "Whether the changes were written can still be found out" #f #f #f)))
    (eq-hashtable-delete! %states connection)
    asked))
