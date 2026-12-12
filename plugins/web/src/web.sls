#!tuna
(import (h2o) (datastar) (json) (haml) (hooks) (options) (tables) (timers))

(define %self (current-owner))

;; The server's threads run this code, so none of it may be a top-level
;; definition, which can change under a running thread.
(module %internals
  (client-record? code-client? connected-clients give-screen! call-page ask-and-wait await-event install-quit-test!
   late-event-count lapsed-wait-count start-server! restart-server!
   stop-server! allow-hosts! refresh-head-files! refresh-upload-handlers! post-start! release-first-screens!
   home-path? action-name? on-main-thread? open-code-client! post-code-input! close-code-client!
   wait-until-applied listening-url as-page-would suspend-for-client-input)

  (define main-thread (get-thread-id))
  (define lock (make-mutex))
  (define wake (make-condition))

  ;; A cancel inside the lock would leave a client half changed, so the
  ;; lock is held masked; a body must not wait.
  (define-syntax with-lock
    (syntax-rules ()
      [(_ e1 e2 ...)
       (call-with-cancellation-masked (lambda (restore) (with-mutex lock e1 e2 ...)))]))

  ;; Only the main thread uses through and removal-timer; the lock guards
  ;; the other mutable fields.
  ;; FIRST is the screen the page carries: #f until a batch draws one,
  ;; and the symbol served once the page has gone with it. TITLE is the
  ;; one the page shows, as far as this plugin knows; #f when it cannot
  ;; know, after the page's stream was opened again. RAN holds the numbers
  ;; of the events given to a waiting command ahead of their turn. SCRIPTS
  ;; go after the waiting screen; CALLS are drawn in every screen until
  ;; the page says it ran them.
  (define-record-type (client make-client client-record?)
    (sealed #t)
    (fields id number code pending (mutable next) (mutable ran) (mutable gap-timer) (mutable removed?) (mutable stream)
            (mutable through) (mutable removal-timer)
            (mutable last) (mutable count) (mutable in-flight) (mutable sent-at) (mutable unconfirmed)
            (mutable waiting) (mutable waiting-timer) (mutable scripts) (mutable calls) (mutable call-count)
            (mutable links) (mutable scripts-version) (mutable title) (mutable first)
            (mutable asks) (mutable held) (mutable deferred) (mutable item-tasks) (mutable quit-cancelled)
            (mutable quit-tests) (mutable wait) (mutable input-readers) (mutable applied-waiters))
    (protocol
      (lambda (new)
        (lambda (id number code links scripts-version)
          (new id number code (make-eqv-hashtable) 1 '() #f #f #f 0 #f #f 0 #f 0 '() #f #f '() '() 0
               links scripts-version "Tuna" #f '() 0 '() '() #f '() #f '() '())))))

  (define-record-type page-call
    (sealed #t)
    (fields number action json))

  ;; DRAWN? is whether the client has been given a screen since the wait
  ;; began, and TIMER ends the wait at its limit.
  (define-record-type page-wait
    (sealed #t)
    (fields type field value resume (mutable drawn?) (mutable timer))
    (protocol
      (lambda (new)
        (lambda (type field value resume) (new type field value resume #f #f)))))

  (define-record-type code-page
    (sealed #t)
    (fields receive-screen receive-call answer owner))

  (define-record-type code-question
    (sealed #t)
    (fields id name value))

  (define (code-client? v)
    (and (client-record? v) (client-code v) #t))

  (define (on-main-thread?) (fx= (get-thread-id) main-thread))

  (define-record-type head-file
    (sealed #t)
    (fields slot name path time bytes version))

  (define configuration-folder (string-append (getenv "HOME") "/.config/tuna"))

  (define clients-by-id (make-hashtable string-hash string=?))
  (define connected '())
  (define opening '())
  (define code-clients '())
  (define first-screens (make-condition))
  (define added 0)
  (define queued 0)
  (define outbox '())
  (define sender #f)
  (define server #f)
  (define server-settings #f)
  (define started? #f)
  (define start-posted? #f)
  (define allowed '())
  (define proxy-secret #f)
  (define reported-types '())
  (define listening-port #f)
  (define first-free-port 7337)

  (define stylesheet-entries '())
  (define script-entries '())
  (define stylesheet-files '())
  (define script-files '())
  (define slots (make-hashtable equal-hash equal?))
  (define links '())
  (define script-hrefs '())
  (define attribute-entries '())
  (define body-attributes '())
  (define upload-entries '())
  (define uploads '())
  (define scripts-version 0)
  (define files-checked 0)

  (define max-held-items 10000)

  (define questions (make-eqv-hashtable))
  (define last-question 0)
  (define confirmation-wait 1000)

  ;; Each event is its own post, so a later one can overtake an earlier
  ;; on the way. A longer wait for a missing number delays the events
  ;; behind a post that was lost; a shorter one loses an event that was
  ;; only late.
  (define gap-wait 0.1)

  ;; A page answers within tens of milliseconds, and a lost answer holds
  ;; its page's input for this long.
  (define await-limit 1)

  (define late-events 0)
  (define lapsed-waits 0)

  ;; What the stream library holds for a page that has not read it yet,
  ;; at most; past it the library fails the stream.
  (define stream-limit (* 4 1024 1024))
  (define removal-seconds 3600)
  (define heartbeat-seconds 15)

  (define (spawn-as-web procedure)
    (call-as-owner %self (lambda () (spawn-task procedure))))

  (define (post-as-web thunk)
    (spawn-as-web (lambda (restore) (thunk))))

  (define (run-after-as-web seconds thunk)
    (call-as-owner %self (lambda () (timers:run-after seconds thunk))))

  ;; A quit names the newest of its client's item tasks that has started:
  ;; the items queued behind a busy command, the quit's own among them, are
  ;; not what it stops. The first quit cancels the task, and a second for
  ;; the same task stops it, as a third C-g overrides inhibit-quit in
  ;; Emacs. A task paused for its client's input is left to read the quit
  ;; as input, as Emacs reads C-g as a key while it waits for one;
  ;; cancelling it too would make one key act twice. Request threads and
  ;; the main thread both reach these, under the lock.
  (define (live-tasks-of tasks)
    (filter (lambda (t) (not (eq? (task-state t) 'done))) tasks))

  (define (live-item-tasks c)
    (live-tasks-of (client-item-tasks c)))

  (define (reading-input? c t)
    (and (memq (task-state t) '(paused woken)) (memq t (client-input-readers c)) #t))

  (define (quit-item-task! c)
    (let ([tasks (live-item-tasks c)])
      (client-item-tasks-set! c tasks)
      (let ([t (find (lambda (t) (memq (task-state t) '(running paused woken))) tasks)])
        (when (and t (not (reading-input? c t)))
          (if (eq? t (client-quit-cancelled c))
              (stop-task t)
              (begin
                (client-quit-cancelled-set! c t)
                (cancel-task t 'quit)))))))

  ;; LEFT runs under the lock. A stop passes every handler, so a wind sees
  ;; the task leave; its after thunk also runs
  ;; each time the loop switches the paused task out, which is no
  ;; leaving. A hold! once the task has left takes nothing, since nothing
  ;; would release it.
  (define (holding c body left)
    (let ([t (current-task)] [hold 'waiting])
      (define (hold!)
        (with-lock
          (when (eq? hold 'waiting)
            (set! hold 'held)
            (client-held-set! c (fx+ (client-held c) 1)))))
      (dynamic-wind
        void
        (lambda () (body hold!))
        (lambda ()
          (unless (and t (memq (task-state t) '(paused woken)))
            (with-lock
              (when (eq? hold 'held) (release-held! c))
              (set! hold 'left)
              (left)))))))

  ;; A reader holds its client from the call of its resume, so a key
  ;; typed after the one it takes acts on what the reader made of it.
  (define (suspend-for-client-input c receiver)
    (let ([t (current-task)])
      (holding c
        (lambda (hold!)
          (with-lock (client-input-readers-set! c (cons t (client-input-readers c))))
          (suspend (lambda (resume) (receiver (lambda (thunk) (resume thunk) (hold!))))))
        (lambda () (client-input-readers-set! c (remq t (client-input-readers c)))))))

  (define (post-item c procedure)
    (let ([t (spawn-as-web procedure)])
      (when t
        (client-item-tasks-set! c (cons t (live-item-tasks c))))))

  (define (enqueue! thunk)
    (set! outbox (cons thunk outbox))
    (condition-signal wake))

  (define (field item name)
    (let ([p (assoc name item)])
      (and p (cdr p))))

  (define (client-with-id id)
    (and (string? id) (hashtable-ref clients-by-id id #f)))

  ;; A client whose page waits for its first screen is drawn too.
  (define (connected-clients)
    (with-lock
      (fold-right (lambda (c cs) (if (memq c cs) cs (add-connected-to c cs))) connected (append opening code-clients))))

  (define (add-connected-to c cs)
    (cond
      [(null? cs) (list c)]
      [(fx< (client-number c) (client-number (car cs))) (cons c cs)]
      [else (cons (car cs) (add-connected-to c (cdr cs)))]))

  ;; Caller holds the lock.
  (define (remove-client! c)
    (client-removed?-set! c #t)
    (let-values ([(ids entries) (hashtable-entries questions)])
      (vector-for-each
        (lambda (id e)
          (when (eq? (car e) c)
            (hashtable-delete! questions id)
            ((cdr e) (lambda () #f))))
        ids entries))
    (end-wait! c #f)
    (drop-waiting! c)
    (hashtable-clear! (client-pending c))
    (time-gap! c)
    (hashtable-delete! clients-by-id (client-id c))
    (set! connected (remq c connected))
    (set! opening (remq c opening))
    (set! code-clients (remq c code-clients))
    (let ([stream (client-stream c)])
      (when stream
        (client-stream-set! c #f)
        (enqueue! (lambda () (reload-page stream)))))
    (wake-applied! c))

  ;; Caller holds the lock. A page without a stream applies nothing until
  ;; a later screen, so a closed stream ends the wait too.
  (define (unapplied? c)
    (and (not (client-removed? c)) (client-stream c) (or (client-in-flight c) (client-waiting c)) #t))

  ;; Caller holds the lock.
  (define (wake-applied! c)
    (unless (unapplied? c)
      (let ([waiters (client-applied-waiters c)])
        (client-applied-waiters-set! c '())
        (for-each (lambda (resume) (resume void)) waiters))))

  (define (wait-until-applied c)
    (suspend
      (lambda (resume)
        (unless (with-lock
                  (and (unapplied? c)
                       (begin (client-applied-waiters-set! c (cons resume (client-applied-waiters c))) #t)))
          (resume void)))))

  ;; Caller holds the lock.
  (define (take-question! id c)
    (let ([e (hashtable-ref questions id #f)])
      (and e (eq? (car e) c)
           (begin (hashtable-delete! questions id) (cdr e)))))

  (define (forget-client! c)
    (let ([timer (client-removal-timer c)])
      (when timer
        (client-removal-timer-set! c #f)
        (timers:cancel! timer)))
    (client-removed c))

  (define (reload-page stream)
    (execute-script stream "location.reload()")
    (stream-close! stream))

  ;; Caller holds the lock, under which events are posted, so each
  ;; client's go in order whichever request thread admits them. An event
  ;; ahead of a missing number waits for it, at most gap-wait, since a
  ;; page posts each event once and a lost post would hold the rest for
  ;; ever. The quit test runs as an event arrives, so a quit stops the
  ;; command ahead of the events queued behind it; a copy of an event
  ;; quits nothing. The value is whether the client was removed.
  (define (admit! c n event)
    (let ([pending (client-pending c)])
      (cond
        [(client-removed? c) #f]
        [(fx< n (client-next c))
         (set! late-events (fx+ late-events 1))
         (when (awaited? c event)
           (end-wait! c event))
         #f]
        [(or (hashtable-contains? pending n) (memv n (client-ran c))) #f]
        [else
         (when (quit? c event)
           (quit-item-task! c))
         (cond
           [(awaited? c event)
            (client-ran-set! c (cons n (client-ran c)))
            (end-wait! c event)]
           [else (hashtable-set! pending n event)])
         (take-in-order! c)
         (time-gap! c)
         (and (fx>= (hashtable-size pending) max-held-items)
              (begin (remove-client! c) #t))])))

  ;; Caller holds the lock. That a call ran is web's own business, and it
  ;; runs no task, so a command that holds its page's later events does
  ;; not keep the call drawn.
  (define (take-in-order! c)
    (let loop ()
      (let* ([n (client-next c)] [event (hashtable-ref (client-pending c) n #f)])
        (cond
          [event
           (hashtable-delete! (client-pending c) n)
           (client-next-set! c (fx+ n 1))
           (cond
             [(equal? (field event "type") "ran") (take-ran! c event)]
             [else
              (set! queued (fx+ queued 1))
              (post-item c (lambda (restore) (run-item c n event restore)))])
           (loop)]
          [(memv n (client-ran c))
           (client-ran-set! c (remv n (client-ran c)))
           (client-next-set! c (fx+ n 1))
           (loop)]))))

  ;; Caller holds the lock. One timer serves all the client's held
  ;; events and passes over one run of missing numbers, so an event
  ;; behind several such runs waits gap-wait for each in turn.
  (define (time-gap! c)
    (let ([timer (client-gap-timer c)] [held? (fx> (hashtable-size (client-pending c)) 0)])
      (cond
        [(and held? (not timer) (not (client-removed? c)))
         (letrec ([timer (run-after-as-web gap-wait
                           (lambda ()
                             (with-lock
                               (when (eq? (client-gap-timer c) timer)
                                 (client-gap-timer-set! c #f)
                                 (pass-over-missing! c)
                                 (time-gap! c)))))])
           (client-gap-timer-set! c timer))]
        [(and timer (not held?))
         (client-gap-timer-set! c #f)
         (timers:cancel! timer)])))

  ;; Caller holds the lock.
  (define (pass-over-missing! c)
    (let ([numbers (hashtable-keys (client-pending c))])
      (unless (fx= (vector-length numbers) 0)
        (let ([next (fold-left fxmin (vector-ref numbers 0) (vector->list numbers))])
          (client-next-set! c next)
          (client-ran-set! c (filter (lambda (n) (fx>= n next)) (client-ran c)))
          (take-in-order! c)))))

  ;; Caller holds the lock. Each plugin's test runs as that plugin, as a
  ;; raise in it is reported. A task spawned by the lock's holder would
  ;; start masked, so the sender posts the report.
  (define (quit? c event)
    (exists
      (lambda (entry)
        (let ([owner (car entry)] [test (cdr entry)])
          (define (report-as-owner e)
            (enqueue! (lambda () (call-as-owner owner (lambda () (spawn-task (lambda (restore) (report e))))))))
          (guard (e [#t (report-as-owner e) #f])
            (call-as-owner owner (lambda () (test event))))))
      (client-quit-tests c)))

  ;; An owner has one test for a client, as it has one entry for a key
  ;; of a table.
  (define (install-quit-test! c owner test)
    (with-lock
      (let ([others (remp (lambda (entry) (equal? (car entry) owner)) (client-quit-tests c))])
        (client-quit-tests-set! c (if test (cons (cons owner test) others) others)))))

  ;; Caller holds the lock. An event without the field is not the one
  ;; awaited, whatever value is.
  (define (awaited? c event)
    (let ([w (client-wait c)])
      (and w
           (equal? (field event "type") (page-wait-type w))
           (let ([named (assoc (page-wait-field w) event)])
             (and named (equal? (cdr named) (page-wait-value w)))))))

  ;; Caller holds the lock.
  (define (end-wait! c value)
    (let ([w (client-wait c)])
      (when w
        (client-wait-set! c #f)
        (cancel-limit! w)
        ((page-wait-resume w) (lambda () value)))))

  (define (cancel-limit! w)
    (let ([timer (page-wait-timer w)])
      (when timer (timers:cancel! timer))))

  ;; Caller holds the lock. For a client that gets no more of what its
  ;; waiting command drew: one given a screen that sends nothing, or
  ;; whose stream has gone.
  (define (limit-wait-now! c)
    (let ([w (client-wait c)])
      (when w
        (page-wait-drawn?-set! w #t)
        (start-limit! c))))

  ;; Caller holds the lock. The limit runs from when the screen drawn
  ;; after the wait began goes to the page, since that screen, which
  ;; carries what the page is to answer, may wait behind one in flight.
  (define (start-limit! c)
    (let ([w (client-wait c)])
      (when (and w (page-wait-drawn? w) (not (page-wait-timer w)))
        (page-wait-timer-set! w
          (run-after-as-web await-limit
            (lambda ()
              (with-lock
                (when (eq? (client-wait c) w)
                  (set! lapsed-waits (fx+ lapsed-waits 1))
                  (end-wait! c #f)))))))))

  ;; A command's later events wait as they do behind a question. The
  ;; awaited event is no item: it goes to the command, ahead of its
  ;; number, and runs no handler.
  (define (await-event c type name value)
    (let ([w #f])
      (holding c
        (lambda (hold!)
          (suspend
            (lambda (resume)
              (hold!)
              (let ([refused
                     (with-lock
                       (cond
                         [(client-wait c)
                          (lambda () (assertion-violation 'web:await "the client already awaits an event" c))]
                         [(or (client-removed? c) (not (or (client-code c) (client-stream c)))) (lambda () #f)]
                         [else
                          (set! w (make-page-wait type name value resume))
                          (client-wait-set! c w)
                          #f]))])
                (when refused (resume refused))))))
        (lambda ()
          (when (and w (eq? (client-wait c) w))
            (client-wait-set! c #f)
            (cancel-limit! w))))))

  (define (late-event-count) (with-lock late-events))

  (define (lapsed-wait-count) (with-lock lapsed-waits))

  (define (post-code-input! c item)
    (unless (with-lock
              (and (not (client-removed? c))
                   (begin (admit! c (client-next c) item) #t)))
      (assertion-violation 'web:post-input! "a closed client" c)))

  ;; While a command waits for its page's answer, the client's later
  ;; items wait too, so they act on what the command made of the answer.
  ;; A quit waits in its turn: it cancelled the command it stops when it
  ;; was admitted, and running before the items ahead of it would leave
  ;; them to run outside what it quit. An item that arrives while earlier
  ;; ones still wait joins them, since it may run before the task that
  ;; releases them continues.
  (define (run-item c seq item restore)
    (unless (with-lock
              (set! queued (fx- queued 1))
              (and (or (fx> (client-held c) 0) (pair? (client-deferred c)))
                   (begin (client-deferred-set! c (append (client-deferred c) (list (cons seq item)))) #t)))
      (handle-in-order c seq item restore)))

  ;; An item task spawned under the lock by a task starts masked, as the
  ;; lock's holder is, so the handler runs through the task's restore, or
  ;; a quit would wait for the command it is meant to stop.
  (define (handle-in-order c seq item restore)
    (dynamic-wind
      (lambda () (timers:set-idle! #f))
      (lambda ()
        (unless (client-removed? c)
          (client-through-set! c seq)
          (parameterize ([current-client c])
            (restore (lambda () (handle-item c item))))))
      (lambda ()
        (when (with-lock (fx= queued 0))
          (timers:set-idle! #t)))))

  ;; Caller holds the lock.
  (define (release-held! c)
    (client-held-set! c (fx- (client-held c) 1))
    (when (and (fx= (client-held c) 0) (pair? (client-deferred c)))
      (post-deferred! c)))

  ;; Caller holds the lock. Each waiting item runs in a task of its own,
  ;; posted before the one ahead of it runs, so a raise, a quit or a pause
  ;; in one leaves the rest to run, as for items that never waited; one
  ;; that holds them in turn holds the rest again.
  (define (post-deferred! c)
    (set! queued (fx+ queued 1))
    (post-item c
      (lambda (restore)
        (let ([next (with-lock
                      (set! queued (fx- queued 1))
                      (let ([items (client-deferred c)])
                        (and (fx= (client-held c) 0) (pair? items)
                             (begin
                               (client-deferred-set! c (cdr items))
                               (when (pair? (cdr items)) (post-deferred! c))
                               (car items)))))])
          (when next
            (handle-in-order c (car next) (cdr next) restore))))))

  ;; The question goes after the screen the batch draws, so the page
  ;; answers about what the asking command has done so far.
  (define (ask-and-wait c name value)
    (let* ([id (begin (set! last-question (fx+ last-question 1)) last-question)]
           [ask (if (client-code c)
                    (make-code-question id name value)
                    (format "tuna.ask(~a, ~s, ~a)" id name (parameterize ([json-escape-html? #t]) (json->string value))))])
      (holding c
        (lambda (hold!)
          (suspend
            (lambda (resume)
              (hold!)
              (unless (with-lock
                        (and (or (client-code c) (client-stream c)) (not (client-removed? c))
                             (begin
                               (hashtable-set! questions id (cons c resume))
                               (client-asks-set! c (append (client-asks c) (list ask)))
                               #t)))
                (resume (lambda () #f))))))
        (lambda () (hashtable-delete! questions id)))))

  ;; Caller holds the lock.
  (define (send-asks! c)
    (let ([asks (client-asks c)] [stream (client-stream c)])
      (client-asks-set! c '())
      (when stream
        (for-each
          (lambda (script)
            (if (client-waiting c)
                (client-scripts-set! c (cons script (client-scripts c)))
                (enqueue! (lambda () (execute-script stream script)))))
          asks))))

  (define (answer request)
    (let ([item (guard (e [(json-error? e) #f]) (bytevector->json (request-body request)))])
      (when (pair? item)
        (let ([id (field item "id")] [c (with-lock (client-with-id (field item "client")))])
          (when (and c (fixnum? id))
            (let ([resume (with-lock (take-question! id c))])
              (when resume
                (let ([value (let ([p (assoc "value" item)]) (if p (cdr p) 'null))])
                  (resume (lambda () value)))))))))
    no-content)

  (define (handle-item c item)
    (let* ([type (field item "type")]
           [handler (and (string? type) (tables:ref input-handlers type #f))])
      (cond
        [handler (call-as-owner (tables:owner input-handlers type) (lambda () (handler c item)))]
        [(member type reported-types) (void)]
        [else
         (set! reported-types (cons type reported-types))
         (report-warning 'web:input-handlers "no handler for items of type ~s" type)])))

  (define no-content (response 204 '() ""))

  (define (json-object? v)
    (and (list? v) (for-all pair? v)))

  (define (signals-event signals)
    (let ([event (field signals "event")])
      (and (json-object? event)
           (let ([n (field event "n")]) (and (fixnum? n) (fx> n 0)))
           event)))

  ;; Caller holds the lock. Every post carries the number of the last
  ;; screen its page applied, so a page that has applied a later screen
  ;; than the one in flight has done with that one too.
  (define (take-applied! c n)
    (client-unconfirmed-set! c (filter (lambda (e) (fx> (car e) n)) (client-unconfirmed c)))
    (let ([in-flight (client-in-flight c)])
      (when (and in-flight (fx>= n in-flight))
        (client-in-flight-set! c #f)
        (let ([waiting (client-waiting c)])
          (when waiting
            (dispatch-screen! c (car waiting) (cdr waiting) (real-time))))
        (wake-applied! c))))

  (define (input request)
    (let ([signals (guard (e [(json-error? e) #f]) (read-signals request))])
      (when (json-object? signals)
        (let ([applied (field signals "applied")] [event (signals-event signals)])
          (let-values ([(c removed?)
                        (with-lock
                          (let ([c (client-with-id (field signals "client"))])
                            (when (and c (fixnum? applied))
                              (take-applied! c applied))
                            (values c (and c event (admit! c (field event "n") event)))))])
            (when removed?
              (post-as-web (lambda () (forget-client! c))))))))
    no-content)

  (define (goodbye request)
    (let ([item (guard (e [(json-error? e) #f]) (bytevector->json (request-body request)))])
      (when (pair? item)
        (let ([c (with-lock
                   (let ([c (client-with-id (field item "client"))])
                     (and c (begin (remove-client! c) c))))])
          (when c
            (post-as-web (lambda () (forget-client! c)))))))
    no-content)

  (define (ascii-letter? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))

  (define (ascii-digit? c) (char<=? #\0 c #\9))

  (define (valid-name? v)
    (and (string? v)
         (fx<= 1 (string-length v) 64)
         (for-all (lambda (c) (or (ascii-letter? c) (ascii-digit? c) (char=? c #\-))) (string->list v))))

  ;; A Datastar expression names an action as a JavaScript identifier, so
  ;; a hyphen cannot be in one.
  (define (action-name? v)
    (and (string? v)
         (fx<= 1 (string-length v) 64)
         (ascii-letter? (string-ref v 0))
         (for-all (lambda (c) (or (ascii-letter? c) (ascii-digit? c))) (string->list v))))

  (define (usable-upload-entry? entry)
    (define (refuse message irritant)
      (unless (member entry upload-entries)
        (report-warning 'web:upload-handlers message irritant))
      #f)
    (cond
      [(not (valid-name? (car entry))) (refuse "the name ~s is not 1 to 64 letters, digits and hyphens" (car entry))]
      [(not (procedure? (cadr entry))) (refuse "~s is not a procedure" (cadr entry))]
      [else #t]))

  (define (refresh-upload-handlers!)
    (let ([entries (table-files upload-handlers)])
      (unless (equal? entries upload-entries)
        (let ([usable (filter usable-upload-entry? entries)])
          (set! upload-entries entries)
          (with-lock (set! uploads usable))))))

  (define upload-failed (response 500 '(("content-type" . "text/plain")) "The upload's handler failed\n"))

  ;; Advice on report may touch editor state, so a handler's raise is
  ;; reported on the main thread, as the handler's module's.
  (define (run-upload entry c body)
    (call-as-owner (caddr entry)
      (lambda ()
        (guard (e [#t (spawn-task (lambda (restore) (report e))) upload-failed])
          ((cadr entry) c body)
          no-content))))

  (define (upload request)
    (let* ([parts (request-parts request "/upload/")]
           [entry (and parts (null? (cdr parts))
                       (let ([name (car parts)]) (with-lock (assoc name uploads))))])
      (cond
        [(not entry) not-found]
        [(with-lock (client-with-id (request-header request "tuna-client")))
         => (lambda (c) (run-upload entry c (request-body request)))]
        [else no-content])))

  (define (signal-client request)
    (let ([signals (guard (e [(json-error? e) #f]) (read-signals request))])
      (and (json-object? signals) (field signals "client"))))

  ;; The post that tells Tuna a screen is applied goes once, as an event
  ;; does: the page's next post carries the number too. It carries no
  ;; event, which goes in a post of its own, so one whose post was lost
  ;; does not arrive late with a screen's.
  (define acknowledgement
    (post "/input"
      (fetch-options [retry-max-count 0] [request-cancellation (request-cancellation disabled)]
                     [filter-signals-include "^(client|applied)$"])))

  (define (screen-element n through content)
    (haml
      (:main ([id "screen"] [data-count n] [data-through through]
              [data-init "$applied = " n "; " acknowledgement])
        (raw-html content))))

  ;; Datastar's framing adds 16 bytes, its data prefix and a newline, to
  ;; each line of an event's elements, and about 120 of event name and
  ;; options before them.
  (define (framed-length bytes)
    (let ([n (bytevector-length bytes)])
      (let loop ([i 0] [size n])
        (if (fx= i n)
            size
            (loop (fx+ i 1) (if (fx= (bytevector-u8-ref bytes i) 10) (fx+ size 16) size))))))

  (define (event-size content)
    (fx+ (framed-length content) 136))

  (define (unconfirmed-bytes c)
    (fold-left (lambda (sum e) (fx+ sum (cdr e))) 0 (client-unconfirmed c)))

  ;; The lock's holder may not post, so the report goes by the sender.
  (define (too-large c size)
    (enqueue!
      (lambda ()
        (post-as-web
          (lambda ()
            (report-warning 'web "a screen of ~a bytes is larger than the stream's limit of ~a, so page ~a keeps the last"
              size stream-limit (client-id c)))))))

  (define (call-too-large c call size)
    (enqueue!
      (lambda ()
        (post-as-web
          (lambda ()
            (report-warning 'web "a call to ~a of ~a bytes cannot go in a screen to page ~a under the stream's limit of ~a, so it is not made"
              (page-call-action call) size (client-id c) stream-limit))))))

  (define (stream-failed c)
    (post-as-web (lambda () (report-warning 'web "the stream to page ~a failed" (client-id c)))))

  ;; Caller holds the lock.
  (define (drop-waiting! c)
    (client-waiting-set! c #f)
    (let ([timer (client-waiting-timer c)])
      (when timer
        (client-waiting-timer-set! c #f)
        (timers:cancel! timer))))

  ;; Caller holds the lock. A page posts once that it has applied a
  ;; screen, so the post may be lost, and the screen waiting behind that
  ;; one would stay here until the page's next post.
  (define (time-waiting! c now)
    (let ([left (fx- confirmation-wait (fx- now (client-sent-at c)))])
      (when (and (fx> left 0) (not (client-waiting-timer c)))
        (letrec ([timer (run-after-as-web (/ left 1000)
                          (lambda ()
                            (with-lock
                              (when (eq? (client-waiting-timer c) timer)
                                (client-waiting-timer-set! c #f)
                                (let ([waiting (client-waiting c)])
                                  (when (fx<= (fx+ (unconfirmed-bytes c) (event-size (car waiting))) stream-limit)
                                    (dispatch-screen! c (car waiting) (cdr waiting) (real-time))))))))])
          (client-waiting-timer-set! c timer)))))

  ;; A screen the stream library cannot hold whole would fail the stream,
  ;; and the page's next stream would be sent the same screen, so it is
  ;; not sent at all. Caller holds the lock.
  (define (dispatch-screen! c content through now)
    (let ([size (event-size content)])
      (drop-waiting! c)
      (start-limit! c)
      (if (fx> size stream-limit)
          (begin (too-large c size) (wake-applied! c))
          (let ([n (fx+ (client-count c) 1)] [stream (client-stream c)] [scripts (reverse (client-scripts c))])
            (client-count-set! c n)
            (client-in-flight-set! c n)
            (client-sent-at-set! c now)
            (client-unconfirmed-set! c (append (client-unconfirmed c) (list (cons n size))))
            (client-scripts-set! c '())
            (enqueue!
              (lambda ()
                (unless (or (patch-elements stream (screen-element n through content))
                            (not (with-lock (eq? (client-stream c) stream))))
                  (stream-failed c))
                (for-each (lambda (script) (execute-script stream script)) scripts)))))))

  ;; The raise may come inside another plugin's draw or command, so the
  ;; removal hook runs in a task of its own. A cancel is its caller's.
  (define (call-code-page c procedure . arguments)
    (let ([owner (code-page-owner (client-code c))])
      (guard (e [(not (cancelled? e))
                 (report e)
                 (when (with-lock (and (not (client-removed? c)) (begin (remove-client! c) #t)))
                   (post-as-web (lambda () (forget-client! c))))
                 #f])
        (call-as-owner owner (lambda () (apply procedure c arguments))))))

  ;; Values cross to a code page and back as JSON, as they would to a
  ;; browser page, so the code that sent or asked sees none a page could
  ;; not give.
  (define (as-page-would value)
    (string->json (json->string value)))

  ;; A code page applies a screen as it receives it, so none is held back.
  (define (give-code-screen! c screen title)
    (let ([content (if (bytevector? screen) screen (html->bytevector screen))])
      (when (with-lock
              (let ([last (client-last c)])
                (and (not (client-removed? c))
                     (not (and last (bytevector=? content last) (equal? title (client-title c))))
                     (begin (client-last-set! c content) (client-title-set! c title) #t))))
        (call-code-page c (code-page-receive-screen (client-code c)) screen title))
      (with-lock (limit-wait-now! c))
      (let ([asks (with-lock (let ([asks (client-asks c)]) (client-asks-set! c '()) asks))]
            [answer (code-page-answer (client-code c))])
        (for-each
          (lambda (q)
            (let ([resume (with-lock (take-question! (code-question-id q) c))])
              (when resume
                (let ([value (call-code-page c
                               (lambda (client name value) (as-page-would (answer client name value)))
                               (code-question-name q) (as-page-would (code-question-value q)))])
                  (resume (lambda () value))))))
          asks))))

  (define (give-screen! c screen title)
    (if (client-code c)
        (give-code-screen! c screen title)
        (give-page-screen! c screen title)))

  ;; The morph keeps an element whose attributes are unchanged, and
  ;; Datastar runs data-init again only when its value changes, so a call
  ;; runs once, when its element first arrives.
  (define (call-element call)
    (let ([n (page-call-number call)])
      (haml (:div ([id "tuna-call-" n] [hidden]
                   [data-init (format "@~a(JSON.parse(el.textContent)); @tunaEvent({type: 'ran', call: ~a})"
                                (page-call-action call) n)])
              (page-call-json call)))))

  ;; Caller holds the lock. Every screen draws every call not yet run, so
  ;; a call that does not fit beside the content would keep every later
  ;; screen from the page; it is ended undrawn. A content too large on its
  ;; own is reported when its screen is not sent, and its calls wait.
  (define (content-and-calls! c content)
    (let ([size (event-size content)])
      (if (or (null? (client-calls c)) (fx> size stream-limit))
          content
          (let loop ([calls (client-calls c)] [size size] [kept '()] [elements '()])
            (if (null? calls)
                (begin
                  (client-calls-set! c (reverse kept))
                  (call-with-bytevector-output-port
                    (lambda (p)
                      (put-bytevector p content)
                      (for-each (lambda (element) (put-bytevector p element)) (reverse elements)))))
                (let* ([call (car calls)]
                       [element (html->bytevector (call-element call))]
                       [with-call (fx+ size (framed-length element))])
                  (if (fx> with-call stream-limit)
                      (begin
                        (call-too-large c call (bytevector-length element))
                        (loop (cdr calls) size kept elements))
                      (loop (cdr calls) with-call (cons call kept) (cons element elements)))))))))

  ;; Caller holds the lock. A page runs its calls in the order drawn, so
  ;; one that ran a call ran those before it.
  (define (take-ran! c event)
    (let ([n (field event "call")])
      (when (fixnum? n)
        (client-calls-set! c (filter (lambda (call) (fx> (page-call-number call) n)) (client-calls c))))))

  (define (give-page-screen! c screen title)
    (let ([content (if (bytevector? screen) screen (html->bytevector screen))]
          [through (client-through c)]
          [now (real-time)])
      (when (fx>= (fx- now files-checked) 1000)
        (set! files-checked now)
        (check-files!))
      (with-lock
        (let ([content (content-and-calls! c content)] [last (client-last c)] [stream (client-stream c)] [w (client-wait c)])
          (when w (page-wait-drawn?-set! w #t))
          (when (memq c opening)
            (client-first-set! c content)
            (client-title-set! c title))
          (when (and stream (not (equal? title (client-title c))))
            (client-title-set! c title)
            (enqueue! (lambda () (patch-elements stream (title-element title)))))
          (when (and stream (not (and last (bytevector=? content last))))
            (client-last-set! c content)
            (if (and (client-in-flight c)
                     (or (fx< (fx- now (client-sent-at c)) confirmation-wait)
                         (fx> (fx+ (unconfirmed-bytes c) (event-size content)) stream-limit)))
                (begin
                  (client-waiting-set! c (cons content through))
                  (time-waiting! c now))
                (dispatch-screen! c content through now)))
          (unless (client-waiting c)
            (start-limit! c))
          (send-asks! c)))))

  ;; A call is drawn in every screen until the page says it ran it, so a
  ;; screen lost with its stream loses no call; a page that reloads is a
  ;; new client and gets none of the old page's calls.
  (define (call-page c name value)
    (let ([json (json->string value)])
      (if (client-code c)
          (let ([call (lambda ()
                        (unless (with-lock (client-removed? c))
                          (call-code-page c (code-page-receive-call (client-code c)) name (string->json json))))])
            (if (on-main-thread?) (call) (post-as-web call)))
          (with-lock
            (unless (client-removed? c)
              (let ([n (fx+ (client-call-count c) 1)])
                (client-call-count-set! c n)
                (client-calls-set! c (append (client-calls c) (list (make-page-call n name json))))))))))

  (define (open-stream! c stream)
    (let ([old (client-stream c)])
      (when old
        (enqueue! (lambda () (stream-close! old)))))
    (client-stream-set! c stream)
    (client-last-set! c (let ([first (client-first c)]) (and (bytevector? first) first)))
    (when (eq? (client-first c) 'served)
      (client-title-set! c #f))
    (client-first-set! c 'served)
    (client-in-flight-set! c #f)
    (client-unconfirmed-set! c '())
    (drop-waiting! c)
    (client-scripts-set! c '())
    (unless (memq c connected)
      (set! connected (add-connected-to c connected)))
    (sync-head! c)
    (wake-applied! c))

  (define (stream-closed! c stream)
    (when (with-lock
            (and (eq? (client-stream c) stream)
                 (begin
                   (client-stream-set! c #f)
                   (drop-waiting! c)
                   (client-scripts-set! c '())
                   (set! connected (remq c connected))
                   (limit-wait-now! c)
                   (wake-applied! c)
                   #t)))
      (post-as-web (lambda () (schedule-removal! c)))))

  (define (schedule-removal! c)
    (unless (or (client-removed? c) (with-lock (client-stream c)) (client-removal-timer c))
      (client-removal-timer-set! c (timers:run-after removal-seconds (lambda () (expire! c))))))

  ;; Posted, so the stream may have closed or the client gone by the time
  ;; this runs, and no plugin may hear of a client after client-removed.
  (define (stream-opened! c)
    (let ([timer (client-removal-timer c)])
      (when timer
        (client-removal-timer-set! c #f)
        (timers:cancel! timer)))
    (when (with-lock (and (not (client-removed? c)) (client-stream c) #t))
      (client-connected c)))

  (define (expire! c)
    (client-removal-timer-set! c #f)
    (when (with-lock
            (and (not (client-removed? c)) (not (client-stream c))
                 (begin (remove-client! c) #t)))
      (client-removed c)))

  (define (screen request)
    (let ([c (with-lock (client-with-id (signal-client request)))])
      (if c
          (letrec ([stream (make-stream (lambda () (stream-closed! c stream)))])
            (if (with-lock (and (not (client-removed? c)) (begin (open-stream! c stream) #t)))
                (post-as-web (lambda () (stream-opened! c)))
                (reload-page stream))
            (sse-response stream))
          (let ([stream (make-stream)])
            (reload-page stream)
            (sse-response stream)))))

  (define (owner-folder owner)
    (let ([source (module-file owner)])
      (if source (path-parent source) configuration-folder)))

  (define (table-files table)
    (map (lambda (entry) (list (car entry) (cdr entry) (tables:owner table (car entry))))
         (tables:entries table)))

  (define (modification-time path)
    (guard (e [(i/o-error? e) #f])
      (file-modification-time path)))

  (define (file-bytes path)
    (guard (e [(i/o-error? e) #f])
      (let ([bytes (call-with-port (open-file-input-port path) get-bytevector-all)])
        (if (eof-object? bytes) #vu8() bytes))))

  (define (cannot-read who what)
    (report-warning who "cannot read the file ~s" what))

  (define (slot-of kind name)
    (or (hashtable-ref slots (cons kind name) #f)
        (let ([slot (fx+ (hashtable-size slots) 1)])
          (hashtable-set! slots (cons kind name) slot)
          slot)))

  ;; A file that cannot be read stays, without bytes, so that it comes back
  ;; once it can be read.
  (define (read-head-file who slot name path old)
    (let* ([time (modification-time path)] [bytes (and time (file-bytes path))])
      (when (and (not bytes) (or (not old) (head-file-bytes old)))
        (cannot-read who path))
      (make-head-file slot name path time bytes
        (cond
          [(not old) 1]
          [(equal? bytes (head-file-bytes old)) (head-file-version old)]
          [else (fx+ (head-file-version old) 1)]))))

  ;; A module imports another of web:scripts by its name in the import
  ;; map, where these name the page's own.
  (define page-module-names '(datastar tuna media))

  (define (read-head-files who kind entries old-entries old-files)
    (let loop ([entries entries] [files '()])
      (if (null? entries)
          (reverse files)
          (let* ([entry (car entries)] [value (cadr entry)]
                 [path (and (string? value)
                            (if (path-absolute? value)
                                value
                                (let ([folder (owner-folder (caddr entry))])
                                  (and folder (string-append folder "/" value)))))])
            (cond
              [(and (eq? kind 'script) (memq (car entry) page-module-names))
               (unless (member entry old-entries)
                 (report-warning who "~s is the name of a module of the page's own" (car entry)))
               (loop (cdr entries) files)]
              [path
               (let* ([slot (slot-of kind (car entry))]
                      [old (find (lambda (f) (fx= (head-file-slot f) slot)) old-files)])
                 (loop (cdr entries)
                       (cons (read-head-file who slot (car entry) path (and old (string=? (head-file-path old) path) old))
                             files)))]
              [else
               (unless (member entry old-entries)
                 (cannot-read who value))
               (loop (cdr entries) files)])))))

  (define (href f)
    (format "/files/~a/~a?v=~a" (head-file-slot f) (percent-encode (path-last (head-file-path f)))
      (head-file-version f)))

  ;; The name is written into the page as it is, so it holds nothing
  ;; that could end it.
  (define (attribute-name? v)
    (and (string? v)
         (fx> (string-length v) 0)
         (for-all (lambda (c) (not (or (char-whitespace? c) (memv c '(#\" #\' #\> #\/ #\= #\nul)))))
                  (string->list v))))

  (define (usable-attributes entries)
    (filter
      (lambda (entry)
        (or (and (attribute-name? (car entry)) (string? (cdr entry)))
            (begin
              (unless (member entry attribute-entries)
                (report-warning 'web:page-attributes "~s is not an attribute's name with a string" (car entry)))
              #f)))
      entries))

  (define (refresh-head-files!)
    (let ([styles (table-files stylesheets)] [modules (table-files scripts)] [attributes (tables:entries page-attributes)])
      (unless (and (equal? styles stylesheet-entries) (equal? modules script-entries) (equal? attributes attribute-entries))
        (let ([new-styles (read-head-files 'web:stylesheets 'stylesheet styles stylesheet-entries stylesheet-files)]
              [new-modules (read-head-files 'web:scripts 'script modules script-entries script-files)]
              [new-attributes (usable-attributes attributes)])
          (set! stylesheet-entries styles)
          (set! script-entries modules)
          (set! attribute-entries attributes)
          (update-head! new-styles new-modules new-attributes)))))

  (define (check-files!)
    (define (check who)
      (lambda (f)
        (if (equal? (modification-time (head-file-path f)) (head-file-time f))
            f
            (read-head-file who (head-file-slot f) (head-file-name f) (head-file-path f) f))))
    (let ([styles (map (check 'web:stylesheets) stylesheet-files)]
          [modules (map (check 'web:scripts) script-files)])
      (unless (and (for-all eq? styles stylesheet-files) (for-all eq? modules script-files))
        (update-head! styles modules body-attributes))))

  ;; A page runs its scripts once, and its body's attributes come with
  ;; it, so one whose scripts or attributes changed reloads.
  (define (update-head! styles modules attributes)
    (let ([new-links (map (lambda (f) (cons (head-file-slot f) (href f))) (filter head-file-bytes styles))]
          [new-hrefs (map (lambda (f) (cons (head-file-name f) (href f))) (filter head-file-bytes modules))])
      (with-lock
        (set! stylesheet-files styles)
        (set! script-files modules)
        (set! links new-links)
        (unless (and (equal? new-hrefs script-hrefs) (equal? attributes body-attributes))
          (set! script-hrefs new-hrefs)
          (set! body-attributes attributes)
          (set! scripts-version (fx+ scripts-version 1)))
        (for-each sync-head! connected))))

  ;; Caller holds the lock. A browser cannot unload a module it has run,
  ;; so a page whose scripts changed reloads. Its stream closes then, so
  ;; the client is disconnected at once, as when a stream closes: a screen
  ;; given meanwhile would fail on the closed stream.
  (define (sync-head! c)
    (let ([stream (client-stream c)])
      (cond
        [(not (fx= (client-scripts-version c) scripts-version))
         (client-scripts-version-set! c scripts-version)
         (client-links-set! c links)
         (client-stream-set! c #f)
         (drop-waiting! c)
         (client-scripts-set! c '())
         (set! connected (remq c connected))
         (limit-wait-now! c)
         (wake-applied! c)
         (enqueue! (lambda () (reload-page stream) (post-as-web (lambda () (schedule-removal! c)))))]
        [(not (eq? (client-links c) links))
         (let ([old (client-links c)] [new links])
           (client-links-set! c new)
           (enqueue! (lambda () (patch-links stream old new))))])))

  (define (title-element text)
    (haml (:title ([id "tuna-title"]) text)))

  (define (link-element link)
    (haml (:link ([id "tuna-stylesheet-" (car link)] [rel "stylesheet"] [href (cdr link)]))))

  (define append-to-head (patch-elements-options [selector "head"] [mode (patch-mode append)]))

  (define (patch-links stream old new)
    (for-each
      (lambda (link)
        (unless (assv (car link) new)
          (patch-elements stream #f
            (patch-elements-options [selector (format "#tuna-stylesheet-~a" (car link))]
                                    [mode (patch-mode remove)]))))
      old)
    (for-each
      (lambda (link)
        (let ([had (assv (car link) old)])
          (cond
            [(not had) (patch-elements stream (link-element link) append-to-head)]
            [(not (string=? (cdr had) (cdr link))) (patch-elements stream (link-element link))])))
      new))

  (define content-types
    '(("css" . "text/css; charset=utf-8") ("js" . "text/javascript; charset=utf-8")
      ("mjs" . "text/javascript; charset=utf-8") ("json" . "application/json")
      ("html" . "text/html; charset=utf-8") ("txt" . "text/plain; charset=utf-8")
      ("svg" . "image/svg+xml") ("png" . "image/png") ("jpg" . "image/jpeg")
      ("jpeg" . "image/jpeg") ("gif" . "image/gif") ("webp" . "image/webp")
      ("ico" . "image/x-icon") ("woff" . "font/woff") ("woff2" . "font/woff2")
      ("ttf" . "font/ttf") ("otf" . "font/otf") ("wasm" . "application/wasm")))

  (define (content-type path)
    (let ([type (assoc (string-downcase (path-extension path)) content-types)])
      (if type (cdr type) "application/octet-stream")))

  (define not-found (response 404 '(("content-type" . "text/plain")) "Not found\n"))

  (define (file-response path bytes)
    (if bytes
        (response 200 (list (cons "content-type" (content-type path)) '("cache-control" . "no-cache"))
          bytes)
        not-found))

  (define (split-path path)
    (let loop ([i (fx- (string-length path) 1)] [end (string-length path)] [parts '()])
      (cond
        [(fx< i 0) (cons (substring path 0 end) parts)]
        [(char=? (string-ref path i) #\/) (loop (fx- i 1) i (cons (substring path (fx+ i 1) end) parts))]
        [else (loop (fx- i 1) end parts)])))

  (define (relative-path parts)
    (and (pair? parts)
         (for-all (lambda (part)
                    (not (or (member part '("" "." ".."))
                             (exists (lambda (c) (char=? c #\nul)) (string->list part)))))
                  parts)
         (fold-left (lambda (path part) (string-append path "/" part)) (car parts) (cdr parts))))

  (define (request-parts request prefix)
    (let ([path (percent-decode (request-path request))])
      (and (fx>= (string-length path) (string-length prefix))
           (string=? (substring path 0 (string-length prefix)) prefix)
           (split-path (substring path (string-length prefix) (string-length path))))))

  (define page-folder (string-append (owner-folder %self) "/web/page"))

  (define (page-file request)
    (let ([file (relative-path (request-parts request "/web/"))])
      (if file
          (let ([path (string-append page-folder "/" file)])
            (file-response path (file-bytes path)))
          not-found)))

  (define (served-file request)
    (let ([parts (request-parts request "/files/")])
      (let ([slot (and parts (pair? (cdr parts)) (string->number (car parts)))]
            [file (and parts (relative-path (cdr parts)))])
        (let ([f (and slot file
                      (with-lock
                        (find (lambda (f) (eqv? (head-file-slot f) slot))
                              (append stylesheet-files script-files))))])
          (cond
            [(not f) not-found]
            [(string=? file (path-last (head-file-path f))) (file-response file (head-file-bytes f))]
            [else
             (let ([path (string-append (path-parent (head-file-path f)) "/" file)])
               (file-response path (file-bytes path)))])))))

  (define (random-id)
    (let ([bytes (call-with-port (open-file-input-port "/dev/urandom")
                   (lambda (p) (get-bytevector-n p 16)))])
      (apply string-append (map (lambda (b) (format "~(~2,'0x~)" b)) (bytevector->u8-list bytes)))))

  ;; A stream can end without an error, as when the server stops or gives
  ;; up on a stream that fell behind, and Datastar opens such a stream again
  ;; only when told to retry always. Its signals go in the address, which
  ;; an event's fields could make longer than a server takes.
  (define screen-action
    (get "/screen" (fetch-options [retry (fetch-retry always)] [retry-max-count 1000000000]
                                  [filter-signals-include "^client$"])))

  ;; A page kept for the back button may be shown again, and then its
  ;; stream reopens, so only a page that is going away says goodbye. The
  ;; browser drops a post that a page makes as it goes, and sends a beacon.
  (define goodbye-action
    "evt.persisted || navigator.sendBeacon('/goodbye', JSON.stringify({client: $client}))")

  (define (page-signals id)
    (json->string (list (cons "client" id) (cons "applied" 0) (cons "event" '()) (cons "_seq" 0))))

  (define (put-attribute p name value)
    (put-char p #\space)
    (put-string p name)
    (put-string p "=\"")
    (string-for-each
      (lambda (c)
        (case c
          [(#\&) (put-string p "&amp;")]
          [(#\<) (put-string p "&lt;")]
          [(#\>) (put-string p "&gt;")]
          [(#\") (put-string p "&quot;")]
          [else (put-char p c)]))
      value)
    (put-char p #\"))

  ;; haml takes an attribute's name as it is written in the form, and the
  ;; plugins' names come from a table, so the body's start tag is written
  ;; here. The plugins' attributes follow the page's own: of two of one
  ;; name a browser keeps the first.
  (define (body-start id attributes)
    (call-with-string-output-port
      (lambda (p)
        (put-string p "<body")
        (for-each
          (lambda (attribute) (put-attribute p (car attribute) (cdr attribute)))
          (cons* (cons "data-signals" (page-signals id))
                 (cons "data-init" screen-action)
                 (cons "data-on:pagehide__window" goodbye-action)
                 attributes))
        (put-char p #\>))))

  (define (body-content first)
    (haml (:main ([id "screen"]) (when first (raw-html first)))))

  (define (import-map modules)
    (parameterize ([json-escape-html? #t])
      (json->string
        (list (cons "imports"
                    (cons* '("datastar" . "/web/datastar-rocket.js") '("tuna" . "/web/tuna.js") '("media" . "/web/media.js")
                           (map (lambda (module) (cons (symbol->string (car module)) (cdr module))) modules)))))))

  ;; The first screen comes inside the page, so the browser paints no
  ;; empty frame before it.
  (define (shell id title-text styles modules attributes first)
    (haml
      (:html ([lang "en"])
        (:head
          (:meta ([charset "utf-8"]))
          (:meta ([name "viewport"] [content "width=device-width, initial-scale=1"]))
          (:meta ([name "color-scheme"] [content "light dark"]))
          (title-element title-text)
          (:script ([type "importmap"]) (import-map modules))
          (:script ([type "module"] [src "/web/datastar-rocket.js"]))
          (:script ([type "module"] [src "/web/tuna.js"]))
          (map link-element styles)
          (map (lambda (module) (haml (:script ([type "module"] [src (cdr module)])))) modules))
        (raw-html (body-start id attributes))
        (body-content first)
        (raw-html "</body>"))))

  (define page-headers
    '(("content-type" . "text/html; charset=utf-8") ("cache-control" . "no-store")))

  (define first-screen-wait 10)

  ;; The page waits for the batch that adds its client, whose end draws
  ;; it: what batch-ended posts runs in the next batch, so its release
  ;; runs once every client is drawn.
  (define (page request)
    (if (string=? (request-path request) "/")
        (let* ([id (random-id)]
               [c (with-lock
                    (set! added (fx+ added 1))
                    (let ([c (make-client id added #f links scripts-version)])
                      (hashtable-set! clients-by-id id c)
                      (set! opening (cons c opening))
                      c))])
          (post-as-web (lambda () (schedule-removal! c) (set! added-now (cons c added-now)) (client-added c)))
          (let-values ([(first title modules attributes)
                        (with-mutex lock
                          (let ([deadline (add-duration (current-time 'time-utc) (make-time 'time-duration 0 first-screen-wait))])
                            (let wait ()
                              (when (and (memq c opening) (time<? (current-time 'time-utc) deadline))
                                (condition-wait first-screens lock deadline)
                                (wait))))
                          (set! opening (remq c opening))
                          (values (let ([first (client-first c)]) (and (bytevector? first) first)) (client-title c)
                                  script-hrefs body-attributes))])
            (response 200 page-headers
              (html->bytevector (shell id title (client-links c) modules attributes first)))))
        not-found))

  (define forbidden (response 403 '(("content-type" . "text/plain")) "Forbidden\n"))

  ;; Whoever reaches 127.0.0.1 is on this machine, which Tuna trusts; a
  ;; peer at another address may be anyone on that network, such as a
  ;; proxy's, so it passes only with the proxy's secret. A web page from
  ;; elsewhere may send a request to the port, but its browser names that
  ;; page's origin.
  (define (allowed? request)
    (let* ([state (with-lock (cons allowed proxy-secret))]
           [names (car state)]
           [host (request-authority request)]
           [origin (request-header request "origin")])
      (and (or (member (request-client-address request) '("127.0.0.1" "::1"))
               (let ([given (request-header request "tuna-proxy-secret")] [secret (cdr state)])
                 (and given secret (secret=? (string->utf8 given) secret))))
           host
           (member (string-downcase host) names)
           (or (not origin)
               (let ([origin (string-downcase origin)])
                 (exists (lambda (name)
                           (or (string=? origin (string-append "http://" name))
                               (string=? origin (string-append "https://" name))))
                         names))))))

  ;; Every byte is compared whatever the first difference, so the time
  ;; taken does not tell a guesser how much of the secret was right.
  (define (secret=? a b)
    (and (fx= (bytevector-length a) (bytevector-length b))
         (let loop ([i 0] [difference 0])
           (if (fx= i (bytevector-length a))
               (fx= difference 0)
               (loop (fx+ i 1)
                     (fxlogor difference (fxlogxor (bytevector-u8-ref a i) (bytevector-u8-ref b i))))))))

  (define (checked handle)
    (handler (lambda (request) (if (allowed? request) (handle request) forbidden))))

  (define (allow-hosts!) (allow-port! listening-port))

  (define (allow-port! p)
    (let ([names (append (if p (list (format "127.0.0.1:~a" p) (format "localhost:~a" p)) '())
                         (map string-downcase (hosts)))])
      (with-lock (set! allowed names))))

  (define (report-later e)
    (post-as-web (lambda () (report e))))

  (define heartbeat (string->utf8 ":\n\n"))

  (define (heartbeat-after t)
    (add-duration t (make-time 'time-duration 0 heartbeat-seconds)))

  ;; Once a stream's response has begun, only this thread writes to it, in
  ;; the order queued: a cancel can split the stream library's own lock when
  ;; its code runs on the main thread. H2O ends a response that writes
  ;; nothing for its I/O timeout, and so may a proxy between, so every page
  ;; gets a comment on a fixed period: a period that any write restarted
  ;; would let a busy page starve an idle one.
  (define (send-loop me)
    (let loop ([next (heartbeat-after (current-time 'time-utc))])
      (let-values ([(work next)
                    (with-mutex lock
                      (let wait ()
                        (let ([now (current-time 'time-utc)])
                          (cond
                            [(not (eq? sender me)) (values #f next)]
                            [(time<=? next now)
                             (values (map (lambda (c)
                                            (let ([stream (client-stream c)])
                                              (lambda () (stream-send! stream heartbeat))))
                                          connected)
                                     (heartbeat-after now))]
                            [(pair? outbox)
                             (let ([work (reverse outbox)])
                               (set! outbox '())
                               (values work next))]
                            [else (condition-wait wake lock next) (wait)]))))])
        (when work
          (for-each (lambda (send) (guard (e [#t (report-later e)]) (send))) work)
          (loop next)))))

  (define (home-path? path)
    (and (fx>= (string-length path) 2) (string=? (substring path 0 2) "~/")))

  ;; The file's text is never put in a report, which may be logged.
  (define (read-proxy-secret path)
    (let ([file (if (home-path? path)
                    (string-append (getenv "HOME") (substring path 1 (string-length path)))
                    path)])
      (guard (e [(i/o-error? e) (report-warning 'web:proxy-secret-file "cannot read the file ~s" path) #f])
        (cond
          [(not (fx= 0 (fxand (get-mode file) #o077)))
           (report-warning 'web:proxy-secret-file "other users can open the file ~s; make its mode 600" path)
           #f]
          [else
           (let* ([text (call-with-port (open-input-file file) get-string-all)]
                  [text (if (eof-object? text) "" text)]
                  [end (let trim ([end (string-length text)])
                         (if (and (fx> end 0) (memv (string-ref text (fx- end 1)) '(#\newline #\return)))
                             (trim (fx- end 1))
                             end))])
             (if (fx< end 16)
                 (begin (report-warning 'web:proxy-secret-file "the secret in ~s is shorter than 16 characters" path) #f)
                 (string->utf8 (substring text 0 end))))]))))

  (define (proxy-address)
    (let* ([address (listen-also)] [file (proxy-secret-file)] [secret (and file (read-proxy-secret file))])
      (with-lock (set! proxy-secret secret))
      (when (and address (not file))
        (report-warning 'web:listen-also "web:proxy-secret-file is not set, so only 127.0.0.1 is listened on"))
      (and secret address)))

  ;; The names are allowed before the port is listened on, so the first
  ;; request finds them.
  (define (listen p addresses)
    (allow-port! p)
    (start-server
      (map (lambda (address) (http-listener address p)) addresses)
      (list (make-host (list (format "127.0.0.1:~a" p))
              ;; Each screen repeats most of the one before. Brotli finds it
              ;; from quality 2 and gains little past 5; zstd from 9 keeps a
              ;; 4 MB window, which avoided the occasional near-whole screen
              ;; lower levels sent; gzip's 32 KB window never reaches it, so
              ;; gzip stays at its fastest.
              (list (route "/screen" (checked screen)
                      (compress (encodings zstd br gzip) (qualities [zstd 9] [br 5] [gzip 1])))
                    (route "/input" (checked input))
                    (route "/answer" (checked answer))
                    (route "/upload/" (checked upload))
                    (route "/goodbye" (checked goodbye))
                    (route "/web/" (checked page-file))
                    (route "/files/" (checked served-file))
                    (route "/" (checked page)))))
      (server-options [on-error report-later]
                      [max-stream-buffer stream-limit]
                      [http1-request-io-timeout (* 4 heartbeat-seconds 1000)])))

  (define (current-settings) (list (port) (listen-also) (proxy-secret-file)))

  ;; An address that cannot be listened on, such as a proxy network not up
  ;; yet, leaves Tuna on 127.0.0.1 rather than nowhere, and is reported.
  ;; A failure on 127.0.0.1, as a port another Tuna holds, is raised, so
  ;; listen-free tries the next port: that Tuna may free the port a moment
  ;; later, and then 127.0.0.1 alone would be taken and the other address
  ;; dropped.
  (define (listen-at p also)
    (define (failed-on-also? e)
      (and (irritants-condition? e) (pair? (condition-irritants e)) (equal? also (car (condition-irritants e)))))
    (if also
        (guard (e [(and (not (cancelled? e)) (failed-on-also? e))
                   (let ([s (listen p '("127.0.0.1"))])
                     (report e)
                     s)])
          (listen p (list "127.0.0.1" also)))
        (listen p '("127.0.0.1"))))

  ;; A bind fails at once on a port another process holds, so Tunas that
  ;; start together each get a port of their own.
  (define (listen-free also)
    (let loop ([p first-free-port])
      (let ([s (guard (e [(and (error? e) (fx< p 65535)) #f]) (listen-at p also))])
        (if s (values s p) (loop (fx+ p 1))))))

  (define (start-server!)
    (set! started? #t)
    (let ([also (proxy-address)] [me (list 'sender)])
      (let-values ([(s p) (if (port) (values (listen-at (port) also) (port)) (listen-free also))])
        (set! server s)
        (set! listening-port p))
      (set! server-settings (current-settings))
      (with-lock (set! sender me))
      (fork-task (lambda (restore) (send-loop me)))
      (printf "Tuna is at ~a\n" (listening-url))
      (flush-output-port (current-output-port))))

  (define (stop-server!)
    (with-lock
      (set! sender #f)
      (condition-broadcast wake))
    (let ([s server])
      (set! server #f)
      (set! listening-port #f)
      (when s (server-stop! s))))

  ;; Taking back a setting, as at exit or when the configuration is
  ;; evaluated again, changes the port too, so the server moves only once
  ;; the code running now has finished, and only if a setting is new.
  (define (restart-server!)
    (when started?
      (call-as-owner %self
        (lambda ()
          (spawn-task
            (lambda (restore)
              (let ([now (current-settings)])
                (cond
                  [(and server (equal? server-settings now)) (void)]
                  ;; Listening again would close the pages' streams, and
                  ;; another process could take the port in between.
                  [(and server (eqv? (car now) listening-port) (equal? (cdr server-settings) (cdr now)))
                   (set! server-settings now)]
                  [else (stop-server!) (start-server!)]))))))))

  ;; Started after the batch the plugin loads in, so that what that batch
  ;; posted runs first, such as settings from the command line, whichever
  ;; plugin loaded first.
  (define (post-start!)
    (unless start-posted?
      (set! start-posted? #t)
      (post-as-web start-server!)))

  ;; Only the main thread uses this list.
  (define added-now '())

  (define (release-first-screens!)
    (for-each
      (lambda (c) (post-as-web (lambda () (with-lock (set! opening (remq c opening)) (condition-broadcast first-screens)))))
      added-now)
    (set! added-now '()))

  ;; A code page's client is in no table a request reads, so no request
  ;; can reach it.
  (define (open-code-client! receive-screen receive-call answer)
    (let ([c (with-lock
               (set! added (fx+ added 1))
               (let ([c (make-client (format "code-~a" added) added
                          (make-code-page receive-screen receive-call answer (current-owner)) '() 0)])
                 (set! code-clients (cons c code-clients))
                 c))])
      (client-added c)
      (client-connected c)
      c))

  (define (close-code-client! c)
    (when (with-lock (and (not (client-removed? c)) (begin (remove-client! c) #t)))
      (forget-client! c)))

  (define (listening-url)
    (and listening-port (format "http://127.0.0.1:~a/" listening-port)))

  (record-writer (record-type-descriptor client)
    (lambda (c p wr) (fprintf p "#<client ~a>" (client-number c)))))

(import %internals)

(options:define-option port #f (lambda (v) (or (not v) (and (fixnum? v) (fx<= 1 v 65535))))
  "The port Tuna listens on, on 127.0.0.1 and on web:listen-also; #f for 7337 or the next free port above it."
  (lambda (v) (restart-server!)))

(options:define-option hosts '() (lambda (v) (and (list? v) (for-all string? v)))
  "Host names, as a Host header gives them, that reach the port besides 127.0.0.1 and localhost."
  (lambda (v) (allow-hosts!)))

(options:define-option listen-also #f (lambda (v) (or (not v) (string? v)))
  "A second numeric address the port is listened on, for a reverse proxy; needs web:proxy-secret-file."
  (lambda (v) (restart-server!)))

(options:define-option proxy-secret-file #f
  ;; Chez counts ~user/ as absolute too, but only ~/ is expanded here.
  (lambda (v)
    (or (not v)
        (and (string? v) (path-absolute? v)
             (or (home-path? v) (not (char=? (string-ref v 0) #\~))))))
  "The file, of mode 600, whose text a request from a peer other than 127.0.0.1 or ::1 must give as Tuna-Proxy-Secret."
  (lambda (v) (restart-server!)))

(hooks:define-hook client-added "Called with a client when its page is served or it is opened.")

(hooks:define-hook client-connected "Called with a client each time its page's stream opens, or when it is opened.")

(hooks:define-hook client-removed "Called with a client that has been removed.")

(tables:define-table input-handlers
  "Maps an item's type to a procedure of the client and the item; web takes the type \"ran\" for itself, so a handler of it is never called.")

(tables:define-table upload-handlers
  "Maps a name to a procedure of a client and a bytevector, called on a server thread with the body of each upload to /upload/NAME.")

(tables:define-table stylesheets "Maps a name to a CSS file that every page links.")

(tables:define-table scripts "Maps a name to a JavaScript module that every page loads.")

(tables:define-table page-attributes
  "Maps an attribute's name to its value, a Datastar expression, on the body of every page; a change reloads the open pages.")

(define current-client
  (make-thread-parameter #f
    (lambda (v)
      (unless (or (not v) (client-record? v))
        (assertion-violation 'web:current-client "not a client or #f" v))
      v)))

(define (suspend-for-input receiver)
  (unless (procedure? receiver)
    (assertion-violation 'web:suspend-for-input "not a procedure" receiver))
  (let ([c (current-client)])
    (if c (suspend-for-client-input c receiver) (suspend receiver))))

(define (clients) (connected-clients))

(define (client? v) (client-record? v))

(define (send-screen! client screen title)
  (unless (client-record? client)
    (assertion-violation 'web:send-screen! "not a client" client))
  (unless (or (html? screen) (bytevector? screen))
    (assertion-violation 'web:send-screen! "not html or a bytevector" screen))
  (unless (string? title)
    (assertion-violation 'web:send-screen! "not a string" title))
  (give-screen! client screen title))

(define (call-page! client name value)
  (unless (client-record? client)
    (assertion-violation 'web:call-page! "not a client" client))
  (unless (action-name? name)
    (assertion-violation 'web:call-page! "not 1 to 64 letters and digits, the first a letter" name))
  (guard (e [(json-error? e) (assertion-violation 'web:call-page! "(json) cannot write it" value)])
    (call-page client name value)))

;; Haml escapes the text as it writes the attribute.
(define (attribute-json value)
  (guard (e [(json-error? e) (assertion-violation 'web:attribute-json "(json) cannot write it" value)])
    (json->string value)))

(define (ask-page client name value)
  (unless (client-record? client)
    (assertion-violation 'web:ask-page "not a client" client))
  (unless (and (string? name)
               (fx<= 1 (string-length name) 64)
               (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\-)))
                        (string->list name)))
    (assertion-violation 'web:ask-page "not 1 to 64 letters, digits and hyphens" name))
  (guard (e [(json-error? e) (assertion-violation 'web:ask-page "(json) cannot write it" value)])
    (json->string value))
  (ask-and-wait client name value))

(define (await client type field value)
  (unless (client-record? client)
    (assertion-violation 'web:await "not a client" client))
  (unless (string? type)
    (assertion-violation 'web:await "not an event's type" type))
  (unless (string? field)
    (assertion-violation 'web:await "not a field's name" field))
  (await-event client type field value))

(define (set-quit-test! client test)
  (unless (client-record? client)
    (assertion-violation 'web:set-quit-test! "not a client" client))
  (unless (or (not test) (procedure? test))
    (assertion-violation 'web:set-quit-test! "not a procedure or #f" test))
  (let ([owner (current-owner)])
    (unless (and owner (not (equal? owner '(tuna))))
      (assertion-violation 'web:set-quit-test! "this code acts for no owner" owner))
    (install-quit-test! client owner test)))

(define (late-events) (late-event-count))

(define (lapsed-waits) (lapsed-wait-count))

(define (open-client receive-screen receive-call answer)
  (unless (on-main-thread?)
    (assertion-violation 'web:open-client "not on the main thread"))
  (for-each
    (lambda (v)
      (unless (procedure? v)
        (assertion-violation 'web:open-client "not a procedure" v)))
    (list receive-screen receive-call answer))
  (open-code-client! receive-screen receive-call answer))

(define (post-input! client item)
  (unless (code-client? client)
    (assertion-violation 'web:post-input! "not a client web:open-client opened" client))
  (unless (and (list? item) (for-all (lambda (p) (and (pair? p) (string? (car p)))) item))
    (assertion-violation 'web:post-input! "not an item" item))
  (post-code-input! client
    (guard (e [(json-error? e) (assertion-violation 'web:post-input! "(json) cannot write it" item)])
      (as-page-would item))))

(define (close-client! client)
  (unless (code-client? client)
    (assertion-violation 'web:close-client! "not a client web:open-client opened" client))
  (unless (on-main-thread?)
    (assertion-violation 'web:close-client! "not on the main thread"))
  (close-code-client! client))

(define (wait-for-applied client)
  (unless (client-record? client)
    (assertion-violation 'web:wait-for-applied "not a client" client))
  (wait-until-applied client))

(define (url) (listening-url))

(advice-add! batch-ended
  (lambda (ended)
    (ended)
    (post-start!)
    (release-first-screens!)
    (refresh-head-files!)
    (refresh-upload-handlers!)))

(on-exit stop-server!)
