#!tuna
(plugin (database session))
(import (hooks) (database driver))

(define %self (current-owner))

(hooks:define-hook changed
  "Called with a session after what database/session:state, stopping? or why answers for it has changed, but for the change between ready and busy, which each request makes.")

(hooks:define-hook data-changed
  "Called with a session when it finds that another connection has changed the data since it looked last. That connection may be another of Tuna's own. A session looks as each request begins and every ten seconds while idle, and only SQLite can tell.")

(define (%check-seconds s) (min 10 (or (%session-idle-seconds s) 10)))

;; How long a statement has to end once asked, before its connection is
;; given up.
(define %closing-seconds 2)

(define %most-parts 8)

;; make-opening runs as a task on the main thread at each opening, where it
;; may ask. It gets the failure when a password was refused, and returns a
;; driver's opening, or #f to leave it at that.
(define-record-type (%session %make-session session?)
  (sealed #t)
  (fields name driver make-opening idle-seconds lock wake
          (mutable queue) (mutable current) (mutable link) (mutable preparing)
          (mutable state) (mutable since) (mutable why) (mutable about) (mutable idle-from)
          (mutable given-up?) (mutable renew?) (mutable closing?) (mutable ended?) (mutable kept?)))

(define-values ()
  (begin
    (record-writer (record-type-descriptor %session) (lambda (r port write) (fprintf port "#<database session ~a>" (%session-name r))))
    (values)))

;; deliver gets how the request ended and a detail, on whichever thread
;; ended it. on is the only link it may run on, or #f for any. reason is
;; why it was asked to stop, or #f.
(define-record-type (%request %make-request request?)
  (sealed #t)
  (fields session key work deliver on-part on owner
          (mutable number) (mutable reason) (mutable parts) (mutable over?)))

;; Those whose threads have not ended.
(define %sessions '())
(define %sessions-lock (make-mutex))

(define (%now) (current-time 'time-monotonic))

(define (%seconds-since t) (let ([d (time-difference (%now) t)]) (+ (time-second d) (/ (time-nanosecond d) 1e9))))

(define-syntax %with-session
  (syntax-rules ()
    [(_ s e1 e2 ...)
     (call-with-cancellation-masked (lambda (restore) (with-mutex (%session-lock s) e1 e2 ...)))]))

(define (%broadcast! s) (condition-broadcast (%session-wake s)))

(define (%tell! s) (call-as-owner %self (lambda () (spawn-task (lambda (restore) (changed s))))))

;; Called with the lock held.
(define (%enter! s state why)
  (let ([request? (and (memq state '(ready busy)) (memq (%session-state s) '(ready busy)))])
    (%session-state-set! s state)
    (%session-since-set! s (current-time 'time-utc))
    (%session-why-set! s why)
    ;; Telling takes a task, which ends a batch, which draws every screen.
    (unless request? (%tell! s))))

(define make
  (case-lambda
    [(name driver make-opening) (make name driver make-opening #f)]
    [(name driver make-opening idle-seconds)
     (unless (string? name) (assertion-violation 'database/session:make "not a name" name))
     (unless (driver? driver) (assertion-violation 'database/session:make "not a driver" driver))
     (unless (procedure? make-opening) (assertion-violation 'database/session:make "not a procedure" make-opening))
     (unless (or (not idle-seconds) (and (real? idle-seconds) (> idle-seconds 0)))
       (assertion-violation 'database/session:make "not a number of seconds" idle-seconds))
     (let ([s (%make-session name driver make-opening idle-seconds (make-mutex) (make-condition)
                '() #f #f #f 'closed (current-time 'time-utc) #f '() (%now) #f #f #f #f #f)])
       (with-mutex %sessions-lock (set! %sessions (cons s %sessions)))
       (call-as-owner %self (lambda () (fork-task (lambda (restore) (%serve! s)))))
       s)]))

(define (%check who s) (unless (session? s) (assertion-violation who "not a session" s)))

;;; What a session says of itself

(define (name s) (%check 'database/session:name s) (%session-name s))

(define (state s) (%check 'database/session:state s) (%session-state s))

(define (since s) (%check 'database/session:since s) (%session-since s))

;; Why it is lost, or idle for one that closed since nobody used it; else
;; #f.
(define (why s) (%check 'database/session:why s) (%session-why s))

(define (about s) (%check 'database/session:about s) (%session-about s))

(define (stopping? s)
  (%check 'database/session:stopping? s)
  (let ([r (%session-current s)]) (and r (%request-reason r) #t)))

;;; Requests

(define (%finish! r how detail)
  (unless (%request-over? r)
    (%request-over?-set! r #t)
    ((%request-deliver r) how detail)))

(define (%interrupt! s r)
  (let ([link (%session-link s)] [number (%request-number r)])
    (when (and link number)
      (call-as-owner %self (lambda () (fork-task (lambda (restore) (link-interrupt! link number))))))))

;; Called with the lock held.
(define (%stop-request! s r reason)
  (cond
    [(memq r (%session-queue s))
     (%session-queue-set! s (remq r (%session-queue s)))
     (%finish! r 'cancelled reason)]
    [(and (eq? r (%session-current s)) (not (%request-reason r)))
     (%request-reason-set! r reason)
     (%interrupt! s r)
     (%broadcast! s)
     (%tell! s)]))

(define (%start! s key work deliver on-part on)
  (let ([r (%make-request s key work deliver on-part on (current-owner) #f #f 0 #f)])
    (%with-session s
      (cond
        [(%session-closing? s) (%finish! r 'cancelled 'closed)]
        [(eq? (%session-state s) 'lost) (%finish! r 'lost (%session-why s))]
        [else
         (when key
           (for-each
             (lambda (old) (when (and old (equal? key (%request-key old))) (%stop-request! s old 'replaced)))
             (cons (%session-current s) (%session-queue s))))
         (%session-queue-set! s (append (%session-queue s) (list r)))
         (%broadcast! s)]))
    r))

(define (%no-part part) (void))

(define (%check-request who s work)
  (%check who s)
  (unless (procedure? work) (assertion-violation who "not a procedure" work))
  (when (eq? (%session-state s) 'lost) (raise (%session-why s))))

;; Queues work, a procedure of a link and a procedure tell, to run on the
;; session's thread. A request with the same key that has not ended is
;; stopped for this one; #f is a key nothing has. receive is called on the
;; main thread as the caller, with
;;   returned and the list of work's values,
;;   raised and the condition,
;;   cancelled and the reason: replaced, stopped, closed, or left where
;;   the work was for a link the session no longer has, or
;;   lost and the failure that says why the connection is gone.
;; Work that was asked to stop and returns all the same has returned, but
;; for one that was replaced. (tell v) hands v to on-part on the main
;; thread before receive is called, waits while several are on their way,
;; and returns #f once work is to stop. on is the link that work belongs
;; to, as what follows in a transaction does, or #f.
(define start!
  (case-lambda
    [(s key work receive) (start! s key work receive %no-part)]
    [(s key work receive on-part) (start! s key work receive on-part #f)]
    [(s key work receive on-part on)
     (%check-request 'database/session:start! s work)
     (unless (procedure? receive) (assertion-violation 'database/session:start! "not a procedure" receive))
     (unless (procedure? on-part) (assertion-violation 'database/session:start! "not a procedure" on-part))
     (let ([owner (current-owner)])
       (%start! s key work
         (lambda (how detail) (call-as-owner owner (lambda () (spawn-task (lambda (restore) (receive how detail))))))
         on-part on))]))

;; Runs work and pauses the calling task until it has ended. Returns its
;; values or raises its condition. The task ends as cancelled when the
;; request was stopped or its connection is lost, which the session itself
;; tells; a task that ends stops its request.
(define call
  (case-lambda
    [(s key work) (call s key work #f)]
    [(s key work on) (%call s key work on)]))

(define (%call s key work on)
  (%check-request 'database/session:call s work)
  (let ([task (current-task)] [request #f] [over? #f])
    (dynamic-wind
      void
      (lambda ()
        (suspend
          (lambda (resume)
            (set! request
              (%start! s key work
                (lambda (how detail)
                  (set! over? #t)
                  (resume
                    (lambda ()
                      (case how
                        [(returned) (apply values detail)]
                        [(raised) (raise detail)]
                        [else (raise (make-cancelled detail))]))))
                %no-part on)))))
      ;; A pause runs the winder too, after which the task goes on.
      (lambda ()
        (unless (or over? (not request) (memq (task-state task) '(paused woken)))
          (cancel! request))))))

(define (cancel! r)
  (unless (request? r) (assertion-violation 'database/session:cancel! "not a request" r))
  (let ([s (%request-session r)]) (%with-session s (%stop-request! s r 'stopped))))

(define (stop! s)
  (%check 'database/session:stop! s)
  (%with-session s (let ([r (%session-current s)]) (when r (%stop-request! s r 'stopped)))))

;; Called with the lock held. Neither the task nor the link takes long to
;; hear it.
(define (%give-up! s)
  (%session-given-up?-set! s #t)
  (let ([preparing (%session-preparing s)] [link (%session-link s)] [r (%session-current s)])
    (when preparing (cancel-task preparing))
    (when link (link-abandon! link))
    ;; SQLite is given up by an interrupt, and forgets one that comes before
    ;; the statement does.
    (when r (%interrupt! s r)))
  (%broadcast! s))

;; Gives the connection up without waiting for the server, which may go on
;; for seconds with what it was doing, and finish it. The session is lost
;; then.
(define (abandon! s)
  (%check 'database/session:abandon! s)
  (%with-session s
    (when (memq (%session-state s) '(connecting ready busy)) (%give-up! s))))

;; For one that was used for more than reading, so that its connection may
;; hold what nobody can list: until the connection ends it is not closed for
;; being idle.
(define (keep! s)
  (%check 'database/session:keep! s)
  (%with-session s (%session-kept?-set! s #t)))

(define (reopen! s)
  (%check 'database/session:reopen! s)
  (%with-session s
    (when (eq? (%session-state s) 'lost)
      (%session-given-up?-set! s #f)
      (%enter! s 'closed #f))))

(define (renew! s)
  (%check 'database/session:renew! s)
  (%with-session s
    (%session-renew?-set! s #t)
    (%broadcast! s)))

(define (close! s)
  (%check 'database/session:close! s)
  (when (%with-session s
          (and (not (%session-closing? s))
               (begin
                 (%session-closing?-set! s #t)
                 (for-each (lambda (r) (%stop-request! s r 'closed)) (%session-queue s))
                 (when (eq? (%session-state s) 'connecting) (%give-up! s))
                 (let ([r (%session-current s)]) (when r (%stop-request! s r 'closed)))
                 (%broadcast! s)
                 #t)))
    (call-as-owner %self (lambda () (fork-task (lambda (restore) (%give-up-late! s)))))))

(define (%duration seconds)
  (make-time 'time-duration (exact (floor (* 1e9 (- seconds (floor seconds))))) (exact (floor seconds))))

(define (%give-up-late! s)
  (let ([start (%now)])
    (%with-session s
      (let wait ()
        (let ([left (- %closing-seconds (%seconds-since start))])
          (cond
            [(%session-ended? s) (void)]
            [(> left 0) (condition-wait (%session-wake s) (%session-lock s) (%duration left)) (wait)]
            [else (%give-up! s)]))))))

(define (wait-closed s)
  (%check 'database/session:wait-closed s)
  (join-task
    (call-as-owner %self
      (lambda ()
        (fork-task
          (lambda (restore)
            (%with-session s
              (let wait ()
                (unless (%session-ended? s)
                  (condition-wait (%session-wake s) (%session-lock s))
                  (wait)))))))))
  (void))

;;; The session's thread

(define (%lost message) (failure-of 'lost #f message #f #f #f))

(define (%next! s)
  (%with-session s
    (let wait ([waited? #f])
      (cond
        [(%session-closing? s) 'close]
        [(and (%session-given-up? s) (not (eq? (%session-state s) 'lost))) 'drop]
        [(%session-renew? s) (%session-renew?-set! s #f) (if (%session-link s) 'renew (wait #f))]
        [(pair? (%session-queue s))
         (let ([r (car (%session-queue s))])
           (%session-queue-set! s (cdr (%session-queue s)))
           (%session-current-set! s r)
           r)]
        [(not (%session-link s)) (condition-wait (%session-wake s) (%session-lock s)) (wait #f)]
        [waited? 'check]
        [else (wait (not (condition-wait (%session-wake s) (%session-lock s) (%duration (%check-seconds s)))))]))))

(define (%close-link! s)
  (let ([link (%with-session s
                (let ([link (%session-link s)]) (%session-link-set! s #f) (%session-kept?-set! s #f) link))])
    ;; The server may be gone, and then there is nothing left to close.
    (when link (guard (c [(failure? c) (void)]) (link-close! link)))))

;; The loss is told once, by the session: those that were waiting only end.
(define (%lose! s c)
  (%close-link! s)
  (%with-session s
    (for-each (lambda (r) (%finish! r 'lost c)) (%session-queue s))
    (%session-queue-set! s '())
    (%enter! s 'lost c)))

(define (%look! s)
  (when (link-check! (%session-link s))
    (call-as-owner %self (lambda () (spawn-task (lambda (restore) (data-changed s)))))))

(define (%check-connection! s)
  (guard (c [(failure? c) (%lose! s c)])
    (%look! s)
    (when (and (%session-idle-seconds s) (>= (%seconds-since (%session-idle-from s)) (%session-idle-seconds s)))
      (cond
        [(or (%session-kept? s) (link-holds? (%session-link s))) (%session-idle-from-set! s (%now))]
        [else (%close-link! s) (%with-session s (%enter! s 'closed 'idle))]))))

;; A raise in a task is reported where it ends, so the task that makes the
;; opening brings its raise back as a value.
(define (%opening s failure)
  (let ([task (%with-session s
                (and (not (%session-given-up? s)) (not (%session-closing? s))
                     (let ([task (call-as-owner %self
                                   (lambda ()
                                     (spawn-task
                                       (lambda (restore)
                                         (guard (c [(not (cancelled? c)) (cons 'raised c)])
                                           (cons 'returned (restore (lambda () ((%session-make-opening s) failure)))))))))])
                       (%session-preparing-set! s task)
                       task)))])
    (unless task (raise (%lost "the connection was given up")))
    (let-values ([(how detail) (join-task task)])
      (%with-session s (%session-preparing-set! s #f))
      (cond
        [(not (eq? how 'returned)) (raise (%lost "connecting was stopped"))]
        [(eq? (caar detail) 'raised) (raise (cdar detail))]
        [(cdar detail)]
        [failure (raise failure)]
        [else (raise (%lost "connecting was stopped"))]))))

(define (%open! s)
  (%with-session s (%enter! s 'connecting #f))
  (let try ([failure #f])
    (let* ([opening (%opening s failure)] [link (make-link (%session-driver s) opening)])
      (%with-session s
        (%session-link-set! s link)
        (when (%session-given-up? s) (link-abandon! link)))
      (let ([refused (guard (c [(and (failure? c) (eq? (failure-kind c) 'password)) c])
                       (link-connect! link)
                       #f)])
        (cond
          [refused (%close-link! s) (try refused)]
          [else (%session-about-set! s (link-about link))])))))

(define (%teller s r)
  (lambda (part)
    (and (%with-session s
           (let wait ()
             (cond
               [(%request-reason r) #f]
               [(fx< (%request-parts r) %most-parts) (%request-parts-set! r (fx+ (%request-parts r) 1)) #t]
               [else (condition-wait (%session-wake s) (%session-lock s)) (wait)])))
         (begin
           (call-as-owner (%request-owner r)
             (lambda ()
               (spawn-task
                 (lambda (restore)
                   (%with-session s
                     (%request-parts-set! r (fx- (%request-parts r) 1))
                     (%broadcast! s))
                   (unless (%request-reason r) ((%request-on-part r) part))))))
           #t))))

(define (%run-work! s r)
  (let ([link (%session-link s)])
    (and (%with-session s
           (and (not (%request-reason r))
                (begin
                  (%request-number-set! r (link-begin! link))
                  (%enter! s 'busy #f)
                  #t)))
         (dynamic-wind
           void
           (lambda () (call-with-values (lambda () ((%request-work r) link (%teller s r))) list))
           (lambda ()
             (link-end! link)
             (%end-transaction! link))))))

;; A transaction belongs to the user only where he types SQL. Elsewhere one
;; that work left behind would hold its locks, or fail every later request.
;; A connection that cannot end it is found lost by the next one.
(define (%end-transaction! link)
  (guard (c [(failure? c) (void)])
    (unless (or (eq? (link-purpose link) 'sql) (eq? (link-transaction link) 'idle))
      (link-run-uncancelled link "rollback"))))

(define (%serve-request! s r)
  (let-values ([(how detail)
                (cond
                  [(and (%request-on r) (not (eq? (%request-on r) (%session-link s)))) (values 'cancelled 'left)]
                  [(and (not (%session-link s)) (%refusal s)) => (lambda (c) (values 'lost c))]
                  [else
                   (guard (c [(and (failure? c) (eq? (failure-kind c) 'lost)) (values 'lost c)]
                             [(%session-given-up? s) (values 'lost (%lost "the connection was given up"))]
                             [#t (values 'raised c)])
                     (%look! s)
                     (values 'returned (%run-work! s r)))])])
    (when (eq? how 'lost) (%lose! s detail))
    (let ([reason (%with-session s
                    (%session-current-set! s #f)
                    (%session-idle-from-set! s (%now))
                    (unless (eq? how 'lost) (%enter! s (if (%session-link s) 'ready 'closed) #f))
                    (%request-reason r))])
      (cond
        [(eq? how 'cancelled) (%finish! r how detail)]
        [(and reason (not (%request-number r))) (%finish! r 'cancelled reason)]
        [(eq? how 'lost) (%finish! r 'lost detail)]
        [(and reason (or (eq? reason 'replaced) (and (eq? how 'raised) (failure? detail) (eq? (failure-kind detail) 'interrupted))))
         (%finish! r 'cancelled reason)]
        [else (%finish! r how detail)]))))

(define (%refusal s)
  (guard (c [(failure? c) c] [#t (%lost (condition-text c))])
    (%open! s)
    #f))

(define (%serve! s)
  (let loop ()
    (let ([next (%next! s)])
      (case next
        [(close)
         (%close-link! s)
         (with-mutex %sessions-lock (set! %sessions (remq s %sessions)))
         (%with-session s
           (%session-ended?-set! s #t)
           (%enter! s 'closed #f)
           (%broadcast! s))]
        [(drop) (%lose! s (%lost "the connection was given up")) (loop)]
        [(renew) (%close-link! s) (%with-session s (%enter! s 'closed #f)) (loop)]
        [(check) (%check-connection! s) (loop)]
        [else (%serve-request! s next) (loop)]))))

(on-exit
  (lambda ()
    (let ([left (with-mutex %sessions-lock %sessions)])
      (for-each close! left)
      (for-each wait-closed left))))
