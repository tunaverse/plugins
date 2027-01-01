#!tuna
(plugin web)
(import (except (h2o) files) (datastar) (json) (haml) (hooks) (options) (tables) (timers) (plugins))

(define %self (current-owner))

;; The server's threads run this code, so none of it may be a top-level
;; definition, which can change under a running thread.
(module %internals
  (client-record? code-client? connected-clients give-screen! call-page await-answers skip-question refuse-resumed refuse-handled
   install-quit-test! late-event-count ignored-answer-count refused-post-count start-server! restart-server!
   stop-server! allow-hosts! refresh-head-files! refresh-file-entries! file-entry-url file-entry-path
   refresh-upload-handlers! post-start! release-first-screens! relative-path split-path home-path? action-name?
   on-main-thread? open-code-client! post-code-input! post-code-report! close-code-client! wait-until-applied
   add-publication! drop-publication! published-path?
   listening-url as-page-would suspend-for-client-input suspend-holding-client call-holding-client command-waiting?
   running-input-number running-input-age started-input-field)

  (define main-thread (get-thread-id))
  (define lock (make-mutex))
  (define wake (make-condition))

  ;; A cancel inside the lock would leave a client half changed, so the
  ;; lock is held masked; a body must not wait.
  (define-syntax with-lock
    (syntax-rules ()
      [(_ e1 e2 ...)
       (call-with-cancellation-masked (lambda (restore) (with-mutex lock e1 e2 ...)))]))

  ;; Only the main thread uses removal-timer; the lock guards the other
  ;; mutable fields.
  ;; FIRST is the screen the page carries: #f until a batch draws one,
  ;; and the symbol served once the page has gone with it. TITLE is the
  ;; one the page shows, as far as this plugin knows; #f when it cannot
  ;; know, after the page's stream was opened again. SCRIPTS go after the
  ;; waiting screen; CALLS are drawn in every screen until the page says
  ;; it ran them.
  ;; INPUTS and REPORTS hold what came ahead of its turn. SEEN-INPUT and
  ;; SEEN-REPORT are the highest numbers any post has shown the page to
  ;; have given out, so a number below them that has not come is missing,
  ;; and the gap fields hold the timer that waits for it. ANSWERED holds
  ;; the numbers of the reports given to a waiting command ahead of their
  ;; turn, and RESUMED the task so answered until an input of the page
  ;; next runs. THROUGH is the last input given to its handler: every
  ;; input after it is unrun. FINISHED is the input up to which every
  ;; input has ended, and ENDED holds the runs of ended inputs after it
  ;; and the runs refused or discarded among the recent ones up to it,
  ;; which each screen tells the page; INPUTS-SHOWN is what the last
  ;; screen sent told.
  ;; FENCE is #f, or unreported once the page's unrun input was discarded,
  ;; reported once the page can be drawn the failure, and then the number
  ;; of the first screen sent since: an input from a page that had not
  ;; applied that screen was typed before the failure showed. FENCED
  ;; counts those. HELD counts what holds the input back, and OWN-WAITS
  ;; those of it that are not questions to the page.
  (define-record-type (client make-client client-record?)
    (sealed #t)
    (fields id number code
            inputs (mutable next-input) (mutable seen-input) (mutable input-gap) (mutable finished) (mutable ended)
            reports (mutable next-report) (mutable seen-report) (mutable report-gap) (mutable answered)
            (mutable removed?) (mutable stream)
            (mutable through) (mutable removal-timer)
            (mutable last) (mutable count) (mutable in-flight) (mutable sent-at) (mutable unconfirmed)
            (mutable waiting) (mutable waiting-timer) (mutable calls) (mutable call-count)
            (mutable links) (mutable scripts-version) (mutable title) (mutable first)
            (mutable held) (mutable own-waits) (mutable deferred) (mutable item-tasks) (mutable quit-cancelled)
            (mutable quit-tests) (mutable quits) (mutable question) (mutable wait) (mutable resumed) (mutable fence) (mutable fenced)
            (mutable inputs-shown) (mutable input-readers) (mutable applied-waiters))
    (protocol
      (lambda (new)
        (lambda (id number code links scripts-version)
          (new id number code
               (make-eqv-hashtable) 1 0 #f 0 '()
               (make-eqv-hashtable) 1 0 #f '()
               #f #f 0 #f #f 0 #f 0 '() #f #f '() 0
               links scripts-version "Tuna" #f 0 '() '() '() #f '() '() 0 #f #f #f 0 #f '() '())))))

  (define-record-type own-wait
    (sealed #t)
    (fields task who (mutable held?))
    (protocol (lambda (new) (lambda (task who) (new task who #f)))))

  (define-record-type page-call
    (sealed #t)
    (fields number action json))

  ;; AFTER is how many of the other kind the page had given out when it
  ;; gave this one out, and APPLIED the last screen it had applied.
  (define-record-type parked
    (sealed #t)
    (fields item after applied))

  (define-record-type ended-run
    (sealed #t)
    (fields first last outcome))

  ;; A page has the inputs it gave out recently still in mind, and a run
  ;; it is told of may be a long one.
  (define recent-inputs 64)

  ;; The input whose handler runs in the current task. A forked thread
  ;; inherits the parameter but handles no input, so the task is kept.
  (define-record-type handled-input
    (sealed #t)
    (fields client number task arrived (mutable ended?)))

  (define current-input (make-thread-parameter #f))

  (define (handling-input)
    (let ([i (current-input)])
      (and i (eq? (handled-input-task i) (current-task)) (not (handled-input-ended? i)) i)))

  (define (running-input-number)
    (let ([i (handling-input)])
      (and i (handled-input-number i))))

  ;; The monotonic clock may stand still while the computer sleeps, and the
  ;; other may be set back.
  (define (seconds-since times)
    (apply max 0
      (map (lambda (t)
             (let ([d (time-difference (current-time (time-type t)) t)]) (+ (time-second d) (/ (time-nanosecond d) 1e9))))
           times)))

  (define (running-input-age)
    (let ([i (handling-input)])
      (if i (seconds-since (handled-input-arrived i)) 0)))

  ;; Maps an input's item to when it came, by two clocks.
  (define arrivals (make-weak-eq-hashtable))

  (define started-items (make-weak-eq-hashtable))

  (define (started-input-field c name)
    (field (with-lock (hashtable-ref started-items c '())) name))

  ;; Caller holds the lock. An input that has ended is never told another
  ;; outcome.
  (define (end-inputs! c first last outcome)
    (let loop ([runs (client-ended c)] [from (fxmax first (fx+ (client-finished c) 1))] [kept '()] [count 0])
      (define (done runs count)
        (settle-ended! c (append (reverse kept) runs))
        count)
      (cond
        [(fx> from last) (done runs count)]
        [(or (null? runs) (fx< last (ended-run-first (car runs))))
         (done (cons (make-ended-run from last outcome) runs) (fx+ count (fx- last from) 1))]
        [(fx< (ended-run-last (car runs)) from) (loop (cdr runs) from (cons (car runs) kept) count)]
        [(fx< from (ended-run-first (car runs)))
         (let ([to (fx- (ended-run-first (car runs)) 1)])
           (loop (cdr runs) (fx+ (ended-run-last (car runs)) 1)
                 (cons* (car runs) (make-ended-run from to outcome) kept) (fx+ count (fx- to from) 1)))]
        [else (loop (cdr runs) (fx+ (ended-run-last (car runs)) 1) (cons (car runs) kept) count)])))

  ;; Caller holds the lock. RUNS are in order and apart.
  (define (settle-ended! c runs)
    (let* ([runs (fold-right
                   (lambda (r acc)
                     (if (and (pair? acc) (eq? (ended-run-outcome r) (ended-run-outcome (car acc)))
                              (fx= (fx+ (ended-run-last r) 1) (ended-run-first (car acc))))
                         (cons (make-ended-run (ended-run-first r) (ended-run-last (car acc)) (ended-run-outcome r)) (cdr acc))
                         (cons r acc)))
                   '() runs)]
           [finished (fold-left (lambda (f r) (if (fx<= (ended-run-first r) (fx+ f 1)) (fxmax f (ended-run-last r)) f))
                                (client-finished c) runs)]
           [oldest (fx- finished (fx- recent-inputs 1))])
      (client-finished-set! c finished)
      (client-ended-set! c
        (fold-right
          (lambda (r acc)
            (cond
              [(fx< (ended-run-last r) oldest) acc]
              [(and (fx<= (ended-run-last r) finished) (eq? (ended-run-outcome r) 'applied)) acc]
              [(fx< (ended-run-first r) oldest) (cons (make-ended-run oldest (ended-run-last r) (ended-run-outcome r)) acc)]
              [else (cons r acc)]))
          '() runs))))

  ;; Caller holds the lock.
  (define (ended? c n)
    (or (fx<= n (client-finished c))
        (exists (lambda (r) (fx<= (ended-run-first r) n (ended-run-last r))) (client-ended c))))

  (define none-ended (json->string (vector 0 (vector))))

  ;; Caller holds the lock.
  (define (inputs-text c)
    (json->string
      (vector (client-finished c)
              (list->vector
                (map (lambda (r) (vector (ended-run-first r) (ended-run-last r) (symbol->string (ended-run-outcome r))))
                     (client-ended c))))))

  ;; Caller holds the lock.
  (define (end-handled! i outcome)
    (let ([c (handled-input-client i)])
      (handled-input-ended?-set! i #t)
      (end-inputs! c (handled-input-number i) (handled-input-number i) outcome)))

  ;; SECONDS is the limit, read when the wait begins since a server thread
  ;; may start the timer. DRAWN? is whether the client has been given a
  ;; screen since the wait began, and TIMER ends the wait at its limit.
  ;; FAILURE is the message of a wait that failed, and RAISED? whether
  ;; its command was told.
  ;; A wait is for the questions numbered from FIRST, one for each place
  ;; in ANSWERS, which holds for each its answer, #f once its asker ended
  ;; it, or UNANSWERED; LEFT counts the unanswered.
  (define-record-type page-wait
    (sealed #t)
    (fields first answers (mutable left) who task resume seconds (mutable drawn?) (mutable timer) (mutable failure)
            (mutable raised?))
    (protocol
      (lambda (new)
        (lambda (first count who task resume seconds)
          (new first (make-vector count unanswered) count who task resume seconds #f #f #f #f)))))

  (define unanswered (string->uninterned-symbol "unanswered"))

  (define-record-type code-page
    (sealed #t)
    (fields receive-screen receive-call owner))

  (define (code-client? v)
    (and (client-record? v) (client-code v) #t))

  (define (on-main-thread?) (fx= (get-thread-id) main-thread))

  (define-record-type head-file
    (sealed #t)
    (fields slot name path time bytes version))

  (define-record-type file-entry
    (sealed #t)
    (fields slot name folder last))

  (define configuration-folder (path-parent (plugins:configuration-file)))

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
  (define by-file? #f)
  (define proxy-secret #f)
  (define reported-types '())
  (define listening-on #f)
  (define first-free-port 7337)

  (define file-table-entries '())
  (define file-table-version #f)
  (define file-entries '())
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

  (define confirmation-wait 1000)

  ;; Each post is its own request, so a later one can overtake an earlier
  ;; on the way. A report says where the page is, and the next says it
  ;; again, so a missing one is waited for only briefly: a longer wait
  ;; delays the keys typed after a report that was lost.
  (define report-gap-wait 0.1)

  ;; An input that is passed over is lost with all typed after it, so it
  ;; is given the time a connection takes to send a post again.
  (define input-gap-wait 1)

  (define late-total 0)
  (define ignored-total 0)
  (define refused-total 0)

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
  ;; cancelling it too would make one key act twice. A report runs no
  ;; command, so its task is none a quit names: one quit while a report
  ;; ran would stop the report and leave the command it was meant for.
  ;; Request threads and the main thread both reach these, under the lock.
  (define (live-tasks-of tasks)
    (filter (lambda (t) (not (eq? (task-state t) 'done))) tasks))

  (define (live-item-tasks c)
    (live-tasks-of (client-item-tasks c)))

  (define (reading-input? c t)
    (and (memq (task-state t) '(paused woken)) (memq t (client-input-readers c)) #t))

  (define (quit-item-task! c n)
    (let ([tasks (live-item-tasks c)])
      (client-item-tasks-set! c tasks)
      (let ([t (find (lambda (t) (memq (task-state t) '(running paused woken))) tasks)])
        (when (and t (not (reading-input? c t)))
          (if (eq? t (client-quit-cancelled c))
              (stop-task t)
              (begin
                (client-quit-cancelled-set! c t)
                (let ([w (client-wait c)])
                  (if (and w (eq? (page-wait-task w) t)) (quit-wait! c w n) (quit-own-wait! c t n)))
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
  ;; The input whose handler became the reader is applied: what the page
  ;; sends next is what it reads.
  (define (suspend-for-client-input c receiver)
    (let ([t (current-task)] [i (handling-input)])
      (holding c
        (lambda (hold!)
          (with-lock
            (when (and i (eq? (handled-input-client i) c)) (end-handled! i 'applied))
            (client-input-readers-set! c (cons t (client-input-readers c))))
          (suspend (lambda (resume) (receiver (lambda (thunk) (resume thunk) (hold!))))))
        (lambda () (client-input-readers-set! c (remq t (client-input-readers c)))))))

  ;; Unlike a reader, a waiter holds its client from the start of its
  ;; pause, since a key typed before it continues must act on what it does.
  (define (suspend-holding-client c receiver)
    (holding-for (make-own-wait (current-task) 'web) c (lambda () (suspend receiver))))

  ;; A guard around the command leaves its body to try a warning against its
  ;; clauses and comes back to go on, so coming back holds again.
  (define (holding-for wait c thunk)
    (let ([t (own-wait-task wait)])
      (dynamic-wind
        (lambda ()
          (with-lock
            (unless (own-wait-held? wait)
              (own-wait-held?-set! wait #t)
              (client-held-set! c (fx+ (client-held c) 1))
              (client-own-waits-set! c (cons wait (client-own-waits c))))))
        thunk
        (lambda ()
          (unless (memq (task-state t) '(paused woken))
            (with-lock
              (own-wait-held?-set! wait #f)
              (client-own-waits-set! c (remq wait (client-own-waits c)))
              (release-held! c)))))))

  (define (command-waiting? c) (with-lock (pair? (client-own-waits c))))

  (define (call-holding-client c who thunk)
    (holding-for (make-own-wait (current-task) who) c thunk))

  ;; Caller holds the lock. An item is noted once it is sure to run: a quit
  ;; that named one about to be put behind a waiting command would leave
  ;; the command waiting.
  (define (note-item-task! c)
    (client-item-tasks-set! c (cons (current-task) (live-item-tasks c))))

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
    (fail-wait! c "its page has gone")
    (drop-waiting! c)
    (hashtable-clear! (client-inputs c))
    (hashtable-clear! (client-reports c))
    (time-gaps! c)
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
  (define (forget-client! c)
    (let ([timer (client-removal-timer c)])
      (when timer
        (client-removal-timer-set! c #f)
        (timers:cancel! timer)))
    (client-removed c))

  (define (reload-page stream)
    (execute-script stream "location.reload()")
    (stream-close! stream))

  ;; Caller holds the lock, under which items are posted, so each
  ;; client's go in order whichever request thread admits them. The quit
  ;; test runs as an input arrives, so a quit stops the command ahead of
  ;; the inputs queued behind it; a copy of an input quits nothing. The
  ;; value is whether the client was removed.
  (define (admit-input! c n after applied item)
    (cond
      [(client-removed? c) #f]
      [(fx< n (client-next-input c))
       (set! late-total (fx+ late-total 1))
       #f]
      [(hashtable-contains? (client-inputs c) n) #f]
      [else
       (when (quit? c item)
         (quit-item-task! c n)
         (client-quits-set! c (cons n (unrun-quits c))))
       (hashtable-set! (client-inputs c) n (make-parked item after applied))
       (hashtable-set! arrivals item (map current-time '(time-monotonic time-utc)))
       (client-seen-input-set! c (fxmax n (client-seen-input c)))
       (client-seen-report-set! c (fxmax after (client-seen-report c)))
       (advance! c)
       (remove-overfull! c)]))

  ;; Caller holds the lock. The answer to the question a command waits on
  ;; resumes it as it arrives: a command must not fail because a report
  ;; that was lost, or an input, stood before its answer.
  (define (admit-report! c r after item)
    (let ([q (field item "q")])
      (define (ignore!)
        (when q (set! ignored-total (fx+ ignored-total 1)))
        #f)
      (cond
        [(client-removed? c) #f]
        [(or (hashtable-contains? (client-reports c) r) (memv r (client-answered c))) (ignore!)]
        [(and q (answers? c q))
         (if (fx< r (client-next-report c))
             (set! late-total (fx+ late-total 1))
             (client-answered-set! c (cons r (client-answered c))))
         (client-seen-report-set! c (fxmax r (client-seen-report c)))
         (client-seen-input-set! c (fxmax after (client-seen-input c)))
         (take-wait! c item)
         (advance! c)
         #f]
        [(fx< r (client-next-report c))
         (set! late-total (fx+ late-total 1))
         (when q (post-unclaimed! c item))
         (ignore!)]
        [else
         (hashtable-set! (client-reports c) r (make-parked item after #f))
         (client-seen-report-set! c (fxmax r (client-seen-report c)))
         (client-seen-input-set! c (fxmax after (client-seen-input c)))
         (advance! c)
         (remove-overfull! c)])))

  ;; Caller holds the lock.
  (define (remove-overfull! c)
    (and (fx>= (fx+ (hashtable-size (client-inputs c)) (hashtable-size (client-reports c)) (length (client-deferred c)))
               max-held-items)
         (begin (remove-client! c) #t)))

  ;; Caller holds the lock. An input runs after the reports the page made
  ;; before it, and a report after the inputs before it, so a key typed
  ;; after a scroll came to rest acts on where the rest left the view, and
  ;; one typed before it does not.
  (define (advance! c)
    (let loop ()
      (let* ([n (client-next-input c)] [r (client-next-report c)]
             [input (hashtable-ref (client-inputs c) n #f)]
             [report (hashtable-ref (client-reports c) r #f)])
        (cond
          [(memv r (client-answered c))
           (client-answered-set! c (remv r (client-answered c)))
           (client-next-report-set! c (fx+ r 1))
           (loop)]
          [(and input (fx< (parked-after input) r))
           (hashtable-delete! (client-inputs c) n)
           (dispatch-input! c n input)
           (loop)]
          [(and report (fx< (parked-after report) n))
           (hashtable-delete! (client-reports c) r)
           (client-next-report-set! c (fx+ r 1))
           (dispatch-report! c (parked-item report))
           (loop)])))
    (time-gaps! c))

  ;; Caller holds the lock. An input typed before the page showed that
  ;; its input was discarded would act on a place the user has not seen,
  ;; so it is discarded too; the first typed after it lifts the fence.
  ;; A discarded input runs nothing, so no batch would draw what became
  ;; of it but for the one posted here.
  (define (dispatch-input! c n input)
    (assert (fx= n (client-next-input c)))
    (client-next-input-set! c (fx+ n 1))
    (let ([fence (client-fence c)] [item (parked-item input)])
      (cond
        [(and fence (not (and (fixnum? fence) (fx>= (parked-applied input) fence))))
         (client-fenced-set! c (fx+ (client-fenced c) 1))
         (end-inputs! c n n 'discarded)
         (enqueue! (lambda () (post-as-web void)))]
        [else
         (when fence
           (let ([fenced (client-fenced c)])
             (client-fence-set! c #f)
             (client-fenced-set! c 0)
             (when (fx> fenced 0)
               (enqueue! (lambda () (post-as-web (lambda () (report-fenced fenced))))))))
         (set! queued (fx+ queued 1))
         (spawn-as-web (lambda (restore) (run-item c n item restore)))])))

  (define (report-fenced count)
    (report-warning 'web "~a more ~a typed before that showed ~a not run"
      count (if (fx= count 1) "input" "inputs") (if (fx= count 1) "was" "were")))

  ;; Caller holds the lock. That a call ran is web's own business. A
  ;; report runs no command, so it does not wait behind one that holds
  ;; its page's input: what the waiting command asked the page may need
  ;; the page told more first. An answer nothing waits for is counted and
  ;; goes to its type's entry for answers no command was given.
  (define (dispatch-report! c item)
    (cond
      [(equal? (field item "type") "ran") (take-ran! c item)]
      [(field item "q")
       => (lambda (q)
            (cond
              [(answers? c q) (take-wait! c item)]
              [else
               (set! ignored-total (fx+ ignored-total 1))
               (post-unclaimed! c item)]))]
      [else
       (set! queued (fx+ queued 1))
       (spawn-as-web
         (lambda (restore)
           (with-lock (set! queued (fx- queued 1)))
           (handle c #f item restore)))]))

  ;; Caller holds the lock.
  (define (time-gaps! c)
    (let ([inputs (client-inputs c)] [reports (client-reports c)] [n (client-next-input c)] [r (client-next-report c)])
      (let ([input-missing? (and (not (client-removed? c)) (fx<= n (client-seen-input c)) (not (hashtable-contains? inputs n)))]
            [report-missing? (and (not (client-removed? c))
                                  (or (hashtable-contains? inputs n)
                                      (and (fx<= r (client-seen-report c)) (not (hashtable-contains? reports r)))))])
        (client-input-gap-set! c
          (time-gap c (client-input-gap c) (and input-missing? n) input-gap-wait client-input-gap lose-input!))
        (client-report-gap-set! c
          (time-gap c (client-report-gap c) (and report-missing? r) report-gap-wait client-report-gap pass-over-reports!)))))

  ;; GAP is #f or the missing number with the timer that waits for it.
  (define (time-gap c gap missing seconds current expire!)
    (cond
      [(and gap missing (fx= (car gap) missing)) gap]
      [else
       (when gap (timers:cancel! (cdr gap)))
       (and missing
            (letrec ([gap (cons missing
                                (run-after-as-web seconds
                                  (lambda ()
                                    (with-lock
                                      (when (eq? (current c) gap)
                                        (expire! c))))))])
              gap))]))

  ;; Caller holds the lock. The reports the next input waits for are
  ;; passed over, or the run of missing ones before the next that came.
  ;; A report that has come and still waits can only be one whose page
  ;; numbered it against its own inputs, and it is dropped.
  (define (pass-over-reports! c)
    (let* ([reports (client-reports c)] [next (client-next-report c)]
           [input (hashtable-ref (client-inputs c) (client-next-input c) #f)]
           [to (fold-left (lambda (to r) (if (fx> r next) (fxmin to r) to))
                          (fx+ (if input (parked-after input) (client-seen-report c)) 1)
                          (vector->list (hashtable-keys reports)))])
      (client-report-gap-set! c #f)
      (when (hashtable-contains? reports next)
        (hashtable-delete! reports next)
        (set! late-total (fx+ late-total 1)))
      (client-next-report-set! c (fxmax to (fx+ next 1)))
      (client-answered-set! c (filter (lambda (r) (fx>= r (client-next-report c))) (client-answered c)))
      (advance! c)))

  ;; Caller holds the lock. The inputs that came after the missing one
  ;; were typed after it, so they are not run without it. Those deferred
  ;; behind a waiting command were typed before it and stay.
  (define (lose-input! c)
    (client-input-gap-set! c #f)
    (let ([count (discard-parked! c)])
      (enqueue!
        (lambda ()
          (post-as-web
            (lambda ()
              (with-lock (show-fence! c))
              (report (lost-input-condition count))))))
      (advance! c)))

  (define (lost-input-condition count)
    (failure-condition 'web (failure-text "an input from this page never arrived" count)))

  (define (failure-condition who text)
    (condition (make-error) (make-who-condition who) (make-message-condition text) (make-irritants-condition '())))

  (define (failure-text why count)
    (if (fx= count 0)
        why
        (format "~a, so ~a ~a typed after it ~a not run" why count (if (fx= count 1) "input" "inputs")
          (if (fx= count 1) "was" "were"))))

  ;; Caller holds the lock. A code page's posts name no screen it has
  ;; applied, so it has no fence: what it posts after the failure runs.
  (define (discard-parked! c)
    (let ([count (hashtable-size (client-inputs c))])
      (end-inputs! c (client-next-input c) (client-seen-input c) 'discarded)
      (hashtable-clear! (client-inputs c))
      (client-next-input-set! c (fxmax (client-next-input c) (fx+ (client-seen-input c) 1)))
      (unless (client-code c)
        (client-fence-set! c 'unreported))
      count))

  ;; Caller holds the lock.
  (define (discard-unrun! c)
    (fx+ (discard-held! c) (discard-parked! c)))

  ;; Caller holds the lock. An input handed to the main loop and not yet
  ;; taken up is in no list, so it is ended here and dropped when its
  ;; turn comes.
  (define (discard-held! c)
    (client-deferred-set! c '())
    (end-inputs! c (fx+ (client-through c) 1) (fx- (client-next-input c) 1) 'discarded))

  (define (unrun-quits c) (remp (lambda (n) (ended? c n)) (client-quits c)))

  ;; Caller holds the lock. W is the wait of the task the quit numbered N cancels.
  ;; Its wait ends here and not when the task next runs, so a second quit
  ;; finds no wait to end again. What came from the page before the quit
  ;; and has not run is discarded, as Emacs discards what was typed ahead
  ;; of a quit. What the page sent after the quit stays, though it came
  ;; first, and no fence is raised, which would discard the quit itself:
  ;; the user knows of a quit without being shown it. An input sent
  ;; before the quit that comes after it is late, and is not counted.
  ;; Nor is an earlier quit, typed to end the command and not for it.
  ;; A quit that comes once the answer has finds no wait, though its
  ;; command may not have run again: what is held behind the command then
  ;; runs after it, as it would had the quit come a moment later.
  (define (quit-wait! c w n)
    (client-wait-set! c #f)
    (cancel-limit! w)
    (leave-answers! c w)
    (let ([count (discard-before! c n)])
      (when (fx> count 0)
        (page-wait-failure-set! w (failure-text "a quit ended it" count)))))

  ;; Caller holds the lock.
  (define (discard-before! c n)
    (let* ([inputs (client-inputs c)]
           [before (filter (lambda (k) (fx< k n)) (vector->list (hashtable-keys inputs)))]
           [quits (length (filter (lambda (q) (fx< q n)) (unrun-quits c)))]
           [count (fx- (fx+ (discard-held! c) (length before)) quits)])
      (end-inputs! c (client-next-input c) (fx- n 1) 'discarded)
      (for-each (lambda (k) (hashtable-delete! inputs k)) before)
      (client-next-input-set! c (fxmax (client-next-input c) n))
      count))

  ;; Caller holds the lock. As quit-wait!, for a command that waits for
  ;; something other than its page.
  (define (quit-own-wait! c t n)
    (let ([wait (find (lambda (w) (eq? (own-wait-task w) t)) (client-own-waits c))])
      (when wait
        (let ([count (discard-before! c n)])
          (when (fx> count 0)
            (enqueue!
              (lambda ()
                (post-as-web
                  (lambda () (report (failure-condition (own-wait-who wait) (failure-text "a quit ended it" count))))))))))))

  ;; Caller holds the lock. From here the next screen given to the page
  ;; is drawn with the failure reported.
  (define (show-fence! c)
    (when (eq? (client-fence c) 'unreported)
      (client-fence-set! c 'reported)))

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

  ;; Caller holds the lock.
  (define (answers? c q)
    (let ([w (client-wait c)])
      (and w (fixnum? q)
           (let ([i (fx- q (page-wait-first w))])
             (and (fx<= 0 i (fx- (vector-length (page-wait-answers w)) 1))
                  (eq? (vector-ref (page-wait-answers w) i) unanswered))))))

  ;; Caller holds the lock.
  (define (take-wait! c item)
    (assert (answers? c (field item "q")))
    (close-question! c (field item "q") item))

  ;; Caller holds the lock. The command resumes once every question of
  ;; its wait has its answer.
  (define (close-question! c q answer)
    (let ([w (client-wait c)])
      (vector-set! (page-wait-answers w) (fx- q (page-wait-first w)) answer)
      (page-wait-left-set! w (fx- (page-wait-left w) 1))
      (when (fx= (page-wait-left w) 0)
        (client-wait-set! c #f)
        (cancel-limit! w)
        (client-resumed-set! c (page-wait-task w))
        (let ([answers (vector->list (page-wait-answers w))])
          ((page-wait-resume w) (lambda () answers))))))

  ;; Caller holds the lock. An answer may tell more than what was asked,
  ;; and its page takes all of it for told, so one that no command is
  ;; given goes to its type's entry for such answers.
  (define (post-unclaimed! c item)
    (set! queued (fx+ queued 1))
    (spawn-as-web
      (lambda (restore)
        (with-lock (set! queued (fx- queued 1)))
        (run-handler c #f '() restore (lambda () (handle-unclaimed c item))))))

  ;; Caller holds the lock.
  (define (leave-answers! c w)
    (vector-for-each
      (lambda (a) (when (and a (not (eq? a unanswered))) (post-unclaimed! c a)))
      (page-wait-answers w))
    (vector-fill! (page-wait-answers w) #f))

  ;; Caller holds the lock. The command gets no answer, so what was typed
  ;; after it, for the place its answer would have made, is not run.
  (define (fail-wait! c why)
    (let ([w (client-wait c)])
      (when w
        (client-wait-set! c #f)
        (cancel-limit! w)
        (leave-answers! c w)
        (let ([count (discard-unrun! c)])
          (page-wait-failure-set! w (failure-text why count))
          (advance! c)
          ((page-wait-resume w) (lambda () (raise-failure c w)))))))

  ;; A cancel that landed between the fence and the raise would leave the
  ;; discard unreported, so both are done masked.
  (define (raise-failure c w)
    (call-with-cancellation-masked
      (lambda (restore)
        (with-lock
          (page-wait-raised?-set! w #t)
          (show-fence! c))
        (error (page-wait-who w) (page-wait-failure w)))))

  ;; Caller holds the lock. A command cancelled before it resumed never
  ;; runs what it was resumed with, so a quit that came as its wait failed
  ;; would leave the discard unsaid and the fence up for good. The lock's
  ;; holder may not post, so the report goes by the sender.
  (define (report-unraised! c w)
    (when (and (page-wait-failure w) (not (page-wait-raised? w)))
      (page-wait-raised?-set! w #t)
      (enqueue!
        (lambda ()
          (post-as-web
            (lambda ()
              (with-lock (show-fence! c))
              (report (failure-condition (page-wait-who w) (page-wait-failure w)))))))))

  ;; The hold ended when the wait returned, and the inputs deferred
  ;; behind it run once the answered command pauses or ends, so only
  ;; until then can they still be discarded. A cancel that landed after
  ;; the discard would leave it unreported, so the raise is masked too.
  (define (refuse-resumed c who why)
    (call-with-cancellation-masked
      (lambda (restore)
        (let ([count (with-lock
                       (and (eq? (client-resumed c) (current-task))
                            (begin
                              (client-resumed-set! c #f)
                              (let ([count (discard-unrun! c)])
                                (show-fence! c)
                                (advance! c)
                                count))))])
          (unless count
            (assertion-violation 'web:refuse-answer "the calling command was not just given an answer by the client" c))
          (error who (failure-text why count))))))

  ;; The inputs typed after a refused one were typed for what it would
  ;; have made, so they are not run either. A cancel that landed after
  ;; the discard would leave it unreported, so the raise is masked too.
  (define (refuse-handled who why)
    (call-with-cancellation-masked
      (lambda (restore)
        (let* ([i (handling-input)]
               [count (and i
                           (let ([c (handled-input-client i)])
                             (with-lock
                               (end-handled! i 'refused)
                               (let ([count (discard-unrun! c)])
                                 (show-fence! c)
                                 (advance! c)
                                 count))))])
          (unless count
            (assertion-violation 'web:refuse-input "no handler of a page's input is running"))
          (error who (failure-text why count))))))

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
          (run-after-as-web (page-wait-seconds w)
            (lambda ()
              (with-lock
                (when (eq? (client-wait c) w)
                  (fail-wait! c (format "its page did not answer in ~a s" (page-wait-seconds w)))))))))))

  ;; A command's later inputs wait as they do behind a question. A page
  ;; whose stream is closed may open it again and answer, so it is waited
  ;; for as long as any other.
  ;; A command cancelled after its last answer came and before it ran
  ;; again was given none of them, so they are left then too.
  (define (await-answers name c who count ask)
    (let ([first (with-lock
                   (and (not (client-wait c))
                        (let ([first (fx+ (client-question c) 1)])
                          (client-question-set! c (fx+ (client-question c) count))
                          first)))]
          [seconds (answer-seconds)]
          [w #f] [given? #f])
      (unless first
        (assertion-violation name "the client already awaits an answer" c))
      (ask (iota-from first count))
      (holding c
        (lambda (hold!)
          (let ([answers
                 (suspend
                   (lambda (resume)
                     (hold!)
                     (let ([refused
                            (with-lock
                              (cond
                                [(client-wait c)
                                 (lambda () (assertion-violation name "the client already awaits an answer" c))]
                                [(client-removed? c) (lambda () (error who "its page has gone"))]
                                [else
                                 (set! w (make-page-wait first count who (current-task) resume seconds))
                                 (client-wait-set! c w)
                                 (client-resumed-set! c #f)
                                 (unless (or (client-code c) (client-stream c))
                                   (limit-wait-now! c))
                                 #f]))])
                       (when refused (resume refused)))))])
            (set! given? #t)
            answers))
        (lambda ()
          (when w
            (when (eq? (client-wait c) w)
              (client-wait-set! c #f)
              (cancel-limit! w))
            (unless given?
              (leave-answers! c w))
            (report-unraised! c w))))))

  (define (iota-from first count)
    (let loop ([i (fx- count 1)] [acc '()])
      (if (fx< i 0) acc (loop (fx- i 1) (cons (fx+ first i) acc)))))

  ;; The value is whether the question was still to be answered.
  (define (skip-question c q)
    (with-lock
      (and (answers? c q)
           (begin (close-question! c q #f) #t))))

  (define (late-event-count) (with-lock late-total))

  (define (ignored-answer-count) (with-lock ignored-total))

  (define (refused-post-count) (with-lock refused-total))

  ;; A code page's items come in the order posted, each after all before
  ;; it.
  (define (post-code-input! c item)
    (unless (with-lock
              (and (not (client-removed? c))
                   (begin (admit-input! c (client-next-input c) (fx- (client-next-report c) 1) 0 item) #t)))
      (assertion-violation 'web:post-input! "a closed client" c)))

  ;; A report's handler tells an older report from a newer by its number,
  ;; so a code page's report carries one too.
  (define (post-code-report! c item)
    (unless (with-lock
              (and (not (client-removed? c))
                   (let ([r (client-next-report c)])
                     (admit-report! c r (fx- (client-next-input c) 1)
                       (append (remp (lambda (f) (equal? (car f) "r")) item) (list (cons "r" r))))
                     #t)))
      (assertion-violation 'web:post-report! "a closed client" c)))

  ;; While a command waits for its page's answer, the client's later
  ;; inputs wait too, so they act on what the command made of the answer.
  ;; A quit waits in its turn: it cancelled the command it stops when it
  ;; was admitted, and running before the inputs ahead of it would leave
  ;; them to run outside what it quit. An input that arrives while earlier
  ;; ones still wait joins them, since it may run before the task that
  ;; releases them continues.
  ;; An input discarded since it was handed over has ended, and does not
  ;; run. One taken up is through under the lock, so no discard ends it
  ;; once it runs.
  (define (run-item c seq item restore)
    (unless (with-lock
              (set! queued (fx- queued 1))
              (cond
                [(ended? c seq) #t]
                [(or (fx> (client-held c) 0) (pair? (client-deferred c)))
                 (client-deferred-set! c (append (client-deferred c) (list (cons seq item))))
                 #t]
                [else
                 (client-through-set! c seq)
                 (note-item-task! c)
                 #f]))
      (handle c seq item restore)))

  ;; An item task spawned under the lock by a task starts masked, as the
  ;; lock's holder is, so the handler runs through the task's restore, or
  ;; a quit would wait for the command it is meant to stop. SEQ is an
  ;; input's number, and #f for a report.
  (define (handle c seq item restore)
    (let ([arrived (with-lock
                     (when seq (hashtable-set! started-items c item))
                     (hashtable-ref arrivals item '()))])
      (run-handler c seq arrived restore (lambda () (handle-item c item)))))

  ;; An input whose handler returns or raises is applied; its wind's
  ;; after thunk runs at each of the task's pauses too, which end
  ;; nothing.
  (define (run-handler c seq arrived restore run)
    (let* ([t (current-task)] [i (and seq (make-handled-input c seq t arrived #f))])
      (dynamic-wind
        (lambda () (timers:set-idle! #f))
        (lambda ()
          (unless (client-removed? c)
            (when seq
              (with-lock
                (assert (fx= (client-held c) 0))
                (client-resumed-set! c #f)))
            (parameterize ([current-client c] [current-input i])
              (restore run))))
        (lambda ()
          (when (with-lock
                  (when (and i (not (handled-input-ended? i)) (not (and t (memq (task-state t) '(paused woken)))))
                    (end-handled! i 'applied))
                  (fx= queued 0))
            (timers:set-idle! #t))))))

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
    (spawn-as-web
      (lambda (restore)
        (let ([next (with-lock
                      (set! queued (fx- queued 1))
                      (let ([items (client-deferred c)])
                        (and (fx= (client-held c) 0) (pair? items)
                             (begin
                               (client-deferred-set! c (cdr items))
                               (client-through-set! c (caar items))
                               (note-item-task! c)
                               (when (pair? (cdr items)) (post-deferred! c))
                               (car items)))))])
          (when next
            (handle c (car next) (cdr next) restore))))))

  (define (handle-item c item)
    (let* ([type (field item "type")]
           [handler (and (string? type) (tables:ref input-handlers type #f))])
      (cond
        [handler (call-as-owner (tables:owner input-handlers type) (lambda () (handler c item)))]
        [(member type reported-types) (void)]
        [else
         (set! reported-types (cons type reported-types))
         (report-warning 'web:input-handlers "no handler for items of type ~s" type)])))

  (define (handle-unclaimed c item)
    (let* ([type (field item "type")]
           [handler (and (string? type) (tables:ref unclaimed-answers type #f))])
      (when handler
        (call-as-owner (tables:owner unclaimed-answers type) (lambda () (handler c item))))))

  (define no-content (response 204 '() ""))

  (define (json-object? v)
    (and (list? v) (for-all pair? v)))

  (define (count? v) (and (fixnum? v) (fx>= v 0)))

  (define (ordinal? v) (and (fixnum? v) (fx> v 0)))

  (define (numbered? item number)
    (and (json-object? item) (ordinal? (field item number))))

  ;; Every key of a kind is asked for, so a post with as many keys as its
  ;; kind has holds no other. A post of no kind is refused whole: its
  ;; number is then missing, which is reported like any input that never
  ;; came.
  (define (post-kind post)
    (and (json-object? post)
         (string? (field post "client"))
         (count? (field post "applied"))
         (let ([event (assoc "event" post)] [report (assoc "report" post)])
           (define (item-post? item number)
             (and (fx= (length post) 4) (count? (field post "after")) (numbered? (cdr item) number)))
           (cond
             [(and event report) #f]
             [event (and (item-post? event "n") 'input)]
             [report (and (item-post? report "r")
                          (let ([q (assoc "q" (cdr report))]) (or (not q) (ordinal? (cdr q))))
                          'report)]
             [else (and (fx= (length post) 2) 'acknowledgement)]))))

  ;; Caller holds the lock.
  (define (admit-post! c kind post)
    (let ([after (field post "after")])
      (case kind
        [(input) (let ([event (field post "event")])
                   (admit-input! c (field event "n") after (field post "applied") event))]
        [(report) (let ([report (field post "report")])
                    (admit-report! c (field report "r") after report))]
        [else #f])))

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

  ;; A page cannot have applied a screen Tuna has not sent it, and a post
  ;; that said so would end the wait for the screen in flight and lift a
  ;; fence. Nothing of a refused post is used, its screen's number
  ;; neither.
  (define (input request)
    (let* ([post (guard (e [(json-error? e) #f]) (bytevector->json (request-body request)))]
           [kind (post-kind post)])
      (let-values ([(c removed?)
                    (with-lock
                      (let* ([c (and kind (client-with-id (field post "client")))]
                             [applied (and c (field post "applied"))])
                        (cond
                          [(not kind) (set! refused-total (fx+ refused-total 1)) (values #f #f)]
                          [(not c) (values #f #f)]
                          [(fx> applied (client-count c)) (set! refused-total (fx+ refused-total 1)) (values #f #f)]
                          [else
                           (take-applied! c applied)
                           (values c (admit-post! c kind post))])))])
        (when removed?
          (post-as-web (lambda () (forget-client! c)))))
      no-content))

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

  ;; The post that tells Tuna a screen is applied goes once, as an input
  ;; does: the page's next post carries the number too. It sends the
  ;; page's signals, so it names the two a post has: a signal of a
  ;; plugin's would be a key no post may have.
  (define acknowledgement
    (post "/input"
      (fetch-options [retry (fetch-retry never)] [request-cancellation (request-cancellation disabled)]
                     [filter-signals-include "^(client|applied)$"])))

  (define (screen-element n inputs content)
    (haml
      (:main ([id "screen"] [data-count n] [data-inputs inputs]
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
              (page-call-action call) size (client-id c) stream-limit)
            (call-refused c (page-call-action call)))))))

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
  ;; not sent at all. INPUTS is as of the draw: the screen shows nothing
  ;; of one that ended since. Caller holds the lock.
  (define (dispatch-screen! c content inputs now)
    (let ([size (event-size content)])
      (drop-waiting! c)
      (start-limit! c)
      ;; A screen too large to send counts too, or each batch would try it again.
      (client-inputs-shown-set! c inputs)
      (if (fx> size stream-limit)
          (begin (too-large c size) (wake-applied! c))
          (let ([n (fx+ (client-count c) 1)] [stream (client-stream c)])
            (client-count-set! c n)
            (client-in-flight-set! c n)
            (client-sent-at-set! c now)
            (client-unconfirmed-set! c (append (client-unconfirmed c) (list (cons n size))))
            (enqueue!
              (lambda ()
                (unless (or (patch-elements stream (screen-element n inputs content))
                            (not (with-lock (eq? (client-stream c) stream))))
                  (stream-failed c))))))))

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
      (with-lock (limit-wait-now! c))))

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
                   [data-init (format "@~a(JSON.parse(el.textContent)); @tunaReport({type: 'ran', call: ~a})"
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
          [now (real-time)])
      (when (fx>= (fx- now files-checked) 1000)
        (set! files-checked now)
        (check-files!))
      (with-lock
        (let ([content (content-and-calls! c content)] [inputs (inputs-text c)] [last (client-last c)] [stream (client-stream c)] [w (client-wait c)])
          (when w (page-wait-drawn?-set! w #t))
          (when (memq c opening)
            (client-first-set! c content)
            (client-title-set! c title))
          (when (and stream (not (equal? title (client-title c))))
            (client-title-set! c title)
            (enqueue! (lambda () (patch-elements stream (title-element title)))))
          ;; A page is told what became of its inputs, though nothing else
          ;; on its screen changed, and one whose input was discarded is
          ;; sent a screen its later input can name.
          (when (and stream
                     (or (eq? (client-fence c) 'reported)
                         (not (equal? inputs (client-inputs-shown c)))
                         (not (and last (bytevector=? content last)))))
            (when (eq? (client-fence c) 'reported)
              (client-fence-set! c (fx+ (client-count c) 1)))
            (client-last-set! c content)
            (if (and (client-in-flight c)
                     (or (fx< (fx- now (client-sent-at c)) confirmation-wait)
                         (fx> (fx+ (unconfirmed-bytes c) (event-size content)) stream-limit)))
                (begin
                  (client-waiting-set! c (cons content inputs))
                  (time-waiting! c now))
                (dispatch-screen! c content inputs now)))
          (unless (client-waiting c)
            (start-limit! c))))))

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
    (let ([first (client-first c)])
      (client-last-set! c (and (bytevector? first) first))
      (client-inputs-shown-set! c (and (bytevector? first) none-ended)))
    (when (eq? (client-first c) 'served)
      (client-title-set! c #f))
    (client-first-set! c 'served)
    (client-in-flight-set! c #f)
    (client-unconfirmed-set! c '())
    (drop-waiting! c)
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

  ;; The URL names the entry's last part, so its folder's other files are
  ;; never served under its slot.
  (define (file-entry-of entry)
    (let ([inside (and (string? (cadr entry)) (relative-path (split-path (cadr entry))))]
          [folder (owner-folder (caddr entry))])
      (and inside
           (make-file-entry (slot-of 'file (car entry)) (car entry)
             (path-parent (string-append folder "/" inside)) (path-last inside)))))

  (define (refresh-file-entries!)
    (let ([version (tables:version files)])
      (unless (eqv? version file-table-version)
        (let* ([entries (table-files files)]
               [usable (let loop ([entries entries] [usable '()])
                         (cond
                           [(null? entries) (reverse usable)]
                           [(file-entry-of (car entries)) => (lambda (e) (loop (cdr entries) (cons e usable)))]
                           [else
                            (unless (member (car entries) file-table-entries)
                              (report-warning 'web:files "~s is not a path inside its plugin's folder" (cadar entries)))
                            (loop (cdr entries) usable)]))])
          (with-lock (set! file-entries usable))
          (set! file-table-entries entries)
          (set! file-table-version version)))))

  (define (usable-file-entry who name path)
    (refresh-file-entries!)
    (let ([e (find (lambda (e) (eq? (file-entry-name e) name)) file-entries)])
      (unless e
        (assertion-violation who "no path inside its plugin's folder is in web:files under the name" name))
      (values e (if path (string-append (file-entry-last e) "/" path) (file-entry-last e)))))

  (define (file-entry-url who name path)
    (let-values ([(e inside) (usable-file-entry who name path)])
      (format "/files/~a/~{~a~^/~}" (file-entry-slot e) (map percent-encode (split-path inside)))))

  (define (file-entry-path who name path)
    (let-values ([(e inside) (usable-file-entry who name path)])
      (string-append (file-entry-folder e) "/" inside)))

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

  (define (entity-tag time bytes)
    (format "\"~x-~x-~x\"" (time-second time) (time-nanosecond time) (bytevector-length bytes)))

  ;; A tag is quoted and holds no quote, so a list of tags names TAG
  ;; exactly when TAG is in its text, whatever W/ stands before it: the
  ;; weak comparison.
  (define (names-tag? field tag)
    (or (string=? field "*")
        (let ([n (string-length tag)])
          (let loop ([i 0])
            (and (fx<= (fx+ i n) (string-length field))
                 (or (string=? (substring field i (fx+ i n)) tag)
                     (loop (fx+ i 1))))))))

  (define (not-modified? request tag)
    (and (member (request-method request) '("GET" "HEAD"))
         (exists (lambda (header)
                   (and (string-ci=? (car header) "if-none-match") (names-tag? (cdr header) tag)))
                 (request-headers request))))

  (define (file-response request path time bytes)
    (if bytes
        (let* ([tag (entity-tag time bytes)]
               [headers (list (cons "etag" tag) '("cache-control" . "no-cache"))])
          (if (not-modified? request tag)
              (response 304 headers "")
              (response 200 (cons (cons "content-type" (content-type path)) headers) bytes)))
        not-found))

  ;; The time is read before the bytes, so a change between the two gives
  ;; new bytes an old tag, which the next request replaces, and never old
  ;; bytes a new tag, which would keep them in the browser.
  (define (disk-file-response request path)
    (let* ([time (modification-time path)] [bytes (and time (file-bytes path))])
      (file-response request path time bytes)))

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
          (disk-file-response request (string-append page-folder "/" file))
          not-found)))

  (define (served-file request)
    (let ([parts (request-parts request "/files/")])
      (let ([slot (and parts (pair? (cdr parts)) (string->number (car parts)))]
            [file (and parts (relative-path (cdr parts)))])
        (let-values ([(f e) (if (and slot file)
                                (with-lock
                                  (values (find (lambda (f) (eqv? (head-file-slot f) slot))
                                                (append stylesheet-files script-files))
                                          (find (lambda (e) (eqv? (file-entry-slot e) slot)) file-entries)))
                                (values #f #f))])
          (cond
            [f
             (if (string=? file (path-last (head-file-path f)))
                 (file-response request file (head-file-time f) (head-file-bytes f))
                 (disk-file-response request (string-append (path-parent (head-file-path f)) "/" file)))]
            [(and e (string=? (cadr parts) (file-entry-last e)))
             (disk-file-response request (string-append (file-entry-folder e) "/" file))]
            [else not-found])))))

  (define published (make-hashtable string-hash string=?))

  ;; Shown in a tab, a type outside this list could run a script as
  ;; Tuna's own page, so the browser saves it instead; an <img> draws an
  ;; answer whatever its disposition.
  (define shown-types '("image/png" "image/jpeg" "image/gif" "image/webp" "application/pdf"))

  (define (add-publication! bytes type name)
    (let ([path (string-append "/published/" (random-id))]
          [answer (response 200
                    (list (cons "content-type" type)
                          (cons "content-disposition"
                            (string-append (if (member (string-downcase type) shown-types) "inline" "attachment")
                              (if name (string-append "; filename*=UTF-8''" (percent-encode name)) "")))
                          '("x-content-type-options" . "nosniff")
                          '("cache-control" . "private, max-age=86400, immutable"))
                    bytes)])
      (with-lock (hashtable-set! published path answer))
      path))

  (define (drop-publication! path) (with-lock (hashtable-delete! published path)))

  (define (published-path? path) (with-lock (hashtable-contains? published path)))

  (define (published-file request)
    (or (with-lock (hashtable-ref published (request-path request) #f)) not-found))

  (define (random-id)
    (let ([bytes (call-with-port (open-file-input-port "/dev/urandom")
                   (lambda (p) (get-bytevector-n p 16)))])
      (apply string-append (map (lambda (b) (format "~(~2,'0x~)" b)) (bytevector->u8-list bytes)))))

  ;; A stream can end without an error, as when the server stops or gives
  ;; up on a stream that fell behind, and Datastar opens such a stream again
  ;; only when told to retry always. Its signals go in the address, which
  ;; a plugin's signals could make longer than a server takes.
  (define screen-action
    (get "/screen" (fetch-options [retry (fetch-retry always)] [retry-max-count 1000000000] [retry-max-wait 5000]
                                  [filter-signals-include "^client$"])))

  ;; A page kept for the back button may be shown again, and then its
  ;; stream reopens, so only a page that is going away says goodbye. The
  ;; browser drops a post that a page makes as it goes, and sends a beacon.
  ;; An app's page, at the app's own scheme, may send neither: sendBeacon
  ;; raises there. The app, which sees the page's stream stop, posts the
  ;; goodbye.
  (define goodbye-action
    "evt.persisted || !location.protocol.startsWith('http') || navigator.sendBeacon('/goodbye', JSON.stringify({client: $client}))")

  ;; The one place that posts an item: the page's code raises it as an
  ;; event and knows no address. An options form takes a payload that is
  ;; a value, not an expression, so the action is written out. The page's
  ;; identity comes last, where no detail replaces it. The listener
  ;; cancels the event, which tells its raiser that it was heard.
  (define item-action
    (string-append "@post('/input', {payload: {...evt.detail, client: $client, applied: $applied}, "
                   "requestCancellation: 'disabled', retry: 'never'})"))

  (define (page-signals id)
    (json->string (list (cons "client" id) (cons "applied" 0))))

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
  ;; The client is drawn a second time as an attribute, for page code
  ;; that sends what no post of the body's can carry, an upload's bytes:
  ;; a signal's value is read only in an attribute's expression.
  (define (body-start id attributes)
    (call-with-string-output-port
      (lambda (p)
        (put-string p "<body")
        (for-each
          (lambda (attribute) (put-attribute p (car attribute) (cdr attribute)))
          (cons* (cons "data-signals" (page-signals id))
                 (cons "data-tuna-client" id)
                 (cons "data-init" screen-action)
                 ;; A wait between tries grows while there is no network, and
                 ;; the browser says when one is back. A hidden page has no
                 ;; stream, and Datastar opens it when the page is shown.
                 (cons "data-on:online__window" (string-append "document.hidden || " screen-action))
                 (cons "data-on:tuna-post__prevent" item-action)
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
          ;; iOS zooms into focused text under 16 px unless a maximum is set,
          ;; and lets a hand pinch all the same.
          (:meta ([name "viewport"] [content "width=device-width, initial-scale=1, maximum-scale=1, interactive-widget=resizes-content"]))
          (:meta ([name "color-scheme"] [content "light dark"]))
          (title-element title-text)
          (:link ([rel "icon"] [href "/web/favicon.ico"]))
          (:link ([rel "apple-touch-icon"] [href "/web/apple-touch-icon.png"]))
          (:script ([type "importmap"]) (import-map modules))
          (:script ([type "module"] [src "/web/datastar-rocket.js"]))
          (:script ([type "module"] [src "/web/tuna.js"]))
          (map link-element styles)
          (map (lambda (module) (haml (:script ([type "module"] [src (cdr module)])))) modules))
        (raw-html (body-start id attributes))
        (body-content first)
        (raw-html "</body>"))))

  ;; A picture may be on a stranger's server, and one a style names can say
  ;; nothing of its own about telling that server the address of this Tuna.
  (define page-headers
    '(("content-type" . "text/html; charset=utf-8") ("cache-control" . "no-store") ("referrer-policy" . "same-origin")))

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
  ;; page's origin. Whoever can open the socket file is this user, whose
  ;; requests come with no address; one on a port may have none too, once
  ;; its connection is broken.
  (define (allowed? request)
    (let* ([state (with-lock (vector allowed proxy-secret by-file?))]
           [hosts (vector-ref state 0)]
           [host (request-authority request)]
           [origin (request-header request "origin")])
      (and (or (vector-ref state 2)
               (member (request-client-address request) '("127.0.0.1" "::1"))
               (let ([given (request-header request "tuna-proxy-secret")] [secret (vector-ref state 1)])
                 (and given secret (secret=? (string->utf8 given) secret))))
           host
           (assoc (string-downcase host) hosts)
           (or (not origin)
               (let ([origin (string-downcase origin)])
                 (exists (lambda (entry) (member origin (cdr entry))) hosts))))))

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

  (define (allow-hosts!) (allow! listening-on))

  ;; No browser reaches a socket file, but an app that shows Tuna's page
  ;; does, and gives the page the origin tuna://localhost. A page at
  ;; http://localhost is then some other program's.
  (define (allow! on)
    (define (at-http name) (list name (string-append "http://" name) (string-append "https://" name)))
    (let ([own (cond
                 [(string? on) '(("localhost" "tuna://localhost"))]
                 [on (map at-http (list (format "127.0.0.1:~a" on) (format "localhost:~a" on)))]
                 [else '()])])
      (with-lock
        (set! by-file? (string? on))
        (set! allowed (append own (map (lambda (name) (at-http (string-downcase name))) (hosts)))))))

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

  (define (expanded-path path)
    (if (home-path? path)
        (string-append (getenv "HOME") (substring path 1 (string-length path)))
        path))

  ;; The file's text is never put in a report, which may be logged.
  (define (read-proxy-secret path)
    (let ([file (expanded-path path)])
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

  ;; A proxy's network, such as Docker's, can come up after Tuna and go
  ;; away while it runs.
  (define (listen p also)
    (serve p
      (cons (http-listener "127.0.0.1" p)
            (if also (list (http-listener also p (listener-options freebind))) '()))
      (format "127.0.0.1:~a" p)))

  (define (listen-on-file path) (serve path (list (unix-listener path)) "localhost"))

  ;; What is allowed is set before Tuna listens, so the first request finds
  ;; it.
  (define (serve on listeners host)
    (allow! on)
    (start-server listeners
      (list (make-host (list host)
              ;; Each screen repeats most of the one before. Brotli finds it
              ;; from quality 2 and gains little past 5; zstd from 9 keeps a
              ;; 4 MB window, which avoided the occasional near-whole screen
              ;; lower levels sent; gzip's 32 KB window never reaches it, so
              ;; gzip stays at its fastest.
              (list (route "/screen" (checked screen)
                      (compress (encodings zstd br gzip) (qualities [zstd 9] [br 5] [gzip 1])))
                    (route "/input" (checked input))
                    (route "/upload/" (checked upload))
                    (route "/goodbye" (checked goodbye))
                    (route "/web/" (checked page-file))
                    (route "/files/" (checked served-file))
                    (route "/published/" (checked published-file))
                    (route "/" (checked page)))))
      (server-options [on-error report-later]
                      [max-stream-buffer stream-limit]
                      [http1-request-io-timeout (* 4 heartbeat-seconds 1000)])))

  (define (current-settings)
    (let ([file (socket-file)])
      (if file (list (expanded-path file)) (list (port) (listen-also) (proxy-secret-file)))))

  ;; An address that cannot be listened on, as when another process holds
  ;; the port there, leaves Tuna on 127.0.0.1 rather than nowhere, and is
  ;; reported. A failure on 127.0.0.1, as a port another Tuna holds, is
  ;; raised, so listen-free tries the next port: that Tuna may free the port
  ;; a moment later, and then 127.0.0.1 alone would be taken and the other
  ;; address dropped.
  (define (listen-at p also)
    (define (failed-on-also? e)
      (and (irritants-condition? e) (pair? (condition-irritants e)) (equal? also (car (condition-irritants e)))))
    (if also
        (guard (e [(and (not (cancelled? e)) (failed-on-also? e))
                   (let ([s (listen p #f)])
                     (report e)
                     s)])
          (listen p also))
        (listen p #f)))

  ;; A bind fails at once on a port another process holds, so Tunas that
  ;; start together each get a port of their own.
  (define (listen-free also)
    (let loop ([p first-free-port])
      (let ([s (guard (e [(and (error? e) (fx< p 65535)) #f]) (listen-at p also))])
        (if s (values s p) (loop (fx+ p 1))))))

  (define (start-server!)
    (set! started? #t)
    (let ([file (and (socket-file) (expanded-path (socket-file)))] [me (list 'sender)])
      (let-values ([(s on) (if file
                               (values (listen-on-file file) file)
                               (let ([also (proxy-address)])
                                 (if (port) (values (listen-at (port) also) (port)) (listen-free also))))])
        (set! server s)
        (set! listening-on on))
      (set! server-settings (current-settings))
      (with-lock (set! sender me))
      (fork-task (lambda (restore) (send-loop me)))
      (printf "Tuna is at ~a\n" (or file (listening-url)))
      (flush-output-port (current-output-port))))

  (define (stop-server!)
    (with-lock
      (set! sender #f)
      (condition-broadcast wake))
    (let ([s server])
      (set! server #f)
      (set! listening-on #f)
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
                  [(and server (eqv? (car now) listening-on) (equal? (cdr server-settings) (cdr now)))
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
  (define (open-code-client! receive-screen receive-call)
    (let ([c (with-lock
               (set! added (fx+ added 1))
               (let ([c (make-client (format "code-~a" added) added
                          (make-code-page receive-screen receive-call (current-owner)) '() 0)])
                 (set! code-clients (cons c code-clients))
                 c))])
      (client-added c)
      (client-connected c)
      c))

  (define (close-code-client! c)
    (when (with-lock (and (not (client-removed? c)) (begin (remove-client! c) #t)))
      (forget-client! c)))

  (define (listening-url)
    (and (fixnum? listening-on) (format "http://127.0.0.1:~a/" listening-on)))

  (record-writer (record-type-descriptor client)
    (lambda (c p wr) (fprintf p "#<client ~a>" (client-number c)))))

(import %internals)

(options:define-option port #f (lambda (v) (or (not v) (and (fixnum? v) (fx<= 1 v 65535))))
  "The port Tuna listens on, on 127.0.0.1 and on web:listen-also; #f for 7337 or the next free port above it."
  (lambda (v) (restart-server!)))

;; An app starts Tuna with the variable set, so that no mistake in init.ss
;; can cut the app off from the Tuna inside it.
(options:define-option socket-file
  (let ([file (getenv "TUNA_WEB_SOCKET")]) (and file (not (string=? file "")) file))
  (lambda (v)
    (or (not v)
        (and (string? v) (fx> (string-length v) 0) (not (memv #\nul (string->list v)))
             (or (home-path? v) (not (char=? (string-ref v 0) #\~))))))
  "A socket file Tuna listens on in place of web:port and web:listen-also, for an app that shows Tuna's page at tuna://localhost; its mode is 600, so no other user can open it. A relative name starts at the folder Tuna was started in. #f for a port. By default the environment variable TUNA_WEB_SOCKET, or #f."
  (lambda (v) (restart-server!)))

(options:define-option hosts '() (lambda (v) (and (list? v) (for-all string? v)))
  "Host names, as a Host header gives them, that reach the port besides 127.0.0.1 and localhost."
  (lambda (v) (allow-hosts!)))

(options:define-option listen-also #f (lambda (v) (or (not v) (string? v)))
  "A second numeric address the port is listened on, for a reverse proxy; needs web:proxy-secret-file. On Linux it may be one the machine does not have yet, so a mistyped one is not reported."
  (lambda (v) (restart-server!)))

(options:define-option proxy-secret-file #f
  ;; Chez counts ~user/ as absolute too, but only ~/ is expanded here.
  (lambda (v)
    (or (not v)
        (and (string? v) (path-absolute? v)
             (or (home-path? v) (not (char=? (string-ref v 0) #\~))))))
  "The file, of mode 600, whose text a request from a peer other than 127.0.0.1 or ::1 must give as Tuna-Proxy-Secret."
  (lambda (v) (restart-server!)))

(options:define-option answer-seconds 5 (lambda (v) (and (real? v) (< 0 v 3600)))
  "The seconds a command waits, with the page's input held, for its page to answer a question; then the command fails and the input typed since is not run.")

(hooks:define-hook client-added "Called with a client when its page is served or it is opened.")

(hooks:define-hook client-connected "Called with a client each time its page's stream opens, or when it is opened.")

(hooks:define-hook client-removed "Called with a client that has been removed.")

(hooks:define-hook call-refused "Called with a client and the name of a call to its page that was too large to be sent.")

(tables:define-table input-handlers
  "Maps the type of an input or a report to a procedure of the client and the item; web takes the type \"ran\" for itself, and a report that answers a question goes to the command that asked, so neither calls a handler.")

(tables:define-table unclaimed-answers
  "Maps a report's type to a procedure of the client and each answer of that type that no command was given: one that came late or a second time, or that a wait held when it failed or was stopped.")

(tables:define-table upload-handlers
  "Maps a name to a procedure of a client and a bytevector, called on a server thread with the body of each upload to /upload/NAME.")

(tables:define-table stylesheets "Maps a name to a CSS file that every page links.")

(tables:define-table scripts "Maps a name to a JavaScript module that every page loads.")

(tables:define-table files "Maps a name to a file or folder that pages may fetch, at the URL web:file-url gives.")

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

(define (suspend-holding-input receiver)
  (unless (procedure? receiver)
    (assertion-violation 'web:suspend-holding-input "not a procedure" receiver))
  (let ([c (current-client)])
    (if c (suspend-holding-client c receiver) (suspend receiver))))

;; Nothing limits the wait, which may be for a slow disk; C-g ends it.
(define (holding-input who thunk)
  (unless (symbol? who)
    (assertion-violation 'web:holding-input "not a name" who))
  (unless (procedure? thunk)
    (assertion-violation 'web:holding-input "not a procedure" thunk))
  (unless (current-task)
    (assertion-violation 'web:holding-input "not in a task"))
  (let ([c (current-client)])
    (if c (call-holding-client c who thunk) (thunk))))

;; Whether a command of the client waits in holding-input or
;; suspend-holding-input. A question to the page holds its input too, but
;; is the page's to end, so it does not count, nor does the command's way
;; on once the page has answered.
(define (command-waits? client)
  (unless (client-record? client)
    (assertion-violation 'web:command-waits? "not a client" client))
  (command-waiting? client))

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

(define (await client who ask)
  (unless (client-record? client)
    (assertion-violation 'web:await "not a client" client))
  (unless (symbol? who)
    (assertion-violation 'web:await "not a name" who))
  (unless (procedure? ask)
    (assertion-violation 'web:await "not a procedure" ask))
  (unless (current-task)
    (assertion-violation 'web:await "not in a task"))
  (car (await-answers 'web:await client who 1 (lambda (questions) (ask (car questions))))))

(define (await-all client who count ask)
  (unless (client-record? client)
    (assertion-violation 'web:await-all "not a client" client))
  (unless (symbol? who)
    (assertion-violation 'web:await-all "not a name" who))
  (unless (and (fixnum? count) (fx<= 1 count 1024))
    (assertion-violation 'web:await-all "not a count from 1 to 1024" count))
  (unless (procedure? ask)
    (assertion-violation 'web:await-all "not a procedure" ask))
  (unless (current-task)
    (assertion-violation 'web:await-all "not in a task"))
  (await-answers 'web:await-all client who count ask))

(define (skip-question! client question)
  (unless (client-record? client)
    (assertion-violation 'web:skip-question! "not a client" client))
  (unless (and (fixnum? question) (fx> question 0))
    (assertion-violation 'web:skip-question! "not a question's number" question))
  (skip-question client question))

(define (refuse-answer client who why)
  (unless (client-record? client)
    (assertion-violation 'web:refuse-answer "not a client" client))
  (unless (symbol? who)
    (assertion-violation 'web:refuse-answer "not a name" who))
  (unless (string? why)
    (assertion-violation 'web:refuse-answer "not a string" why))
  (refuse-resumed client who why))

(define (input-number) (running-input-number))

;; For a command that must do nothing late: its input may have waited
;; behind another.
(define (input-age) (running-input-age))

(define (input-field client name)
  (unless (client-record? client)
    (assertion-violation 'web:input-field "not a client" client))
  (unless (string? name)
    (assertion-violation 'web:input-field "not a string" name))
  (started-input-field client name))

(define (refuse-input who why)
  (unless (symbol? who)
    (assertion-violation 'web:refuse-input "not a name" who))
  (unless (string? why)
    (assertion-violation 'web:refuse-input "not a string" why))
  (refuse-handled who why))

(define (set-quit-test! client test)
  (unless (client-record? client)
    (assertion-violation 'web:set-quit-test! "not a client" client))
  (unless (or (not test) (procedure? test))
    (assertion-violation 'web:set-quit-test! "not a procedure or #f" test))
  (let ([owner (current-owner)])
    (unless (and owner (not (equal? owner '(kernel))))
      (assertion-violation 'web:set-quit-test! "this code acts for no owner" owner))
    (install-quit-test! client owner test)))

(define (late-events) (late-event-count))

(define (ignored-answers) (ignored-answer-count))

(define (refused-posts) (refused-post-count))

(define (open-client receive-screen receive-call)
  (unless (on-main-thread?)
    (assertion-violation 'web:open-client "not on the main thread"))
  (for-each
    (lambda (v)
      (unless (procedure? v)
        (assertion-violation 'web:open-client "not a procedure" v)))
    (list receive-screen receive-call))
  (open-code-client! receive-screen receive-call))

(define (post-input! client item)
  (unless (code-client? client)
    (assertion-violation 'web:post-input! "not a client web:open-client opened" client))
  (unless (and (list? item) (for-all (lambda (p) (and (pair? p) (string? (car p)))) item))
    (assertion-violation 'web:post-input! "not an item" item))
  (post-code-input! client
    (guard (e [(json-error? e) (assertion-violation 'web:post-input! "(json) cannot write it" item)])
      (as-page-would item))))

(define (post-report! client item)
  (unless (code-client? client)
    (assertion-violation 'web:post-report! "not a client web:open-client opened" client))
  (unless (and (list? item) (for-all (lambda (p) (and (pair? p) (string? (car p)))) item))
    (assertion-violation 'web:post-report! "not an item" item))
  (let ([q (assoc "q" item)])
    (unless (or (not q) (and (fixnum? (cdr q)) (fx> (cdr q) 0)))
      (assertion-violation 'web:post-report! "not a question's number" (cdr q))))
  (post-code-report! client
    (guard (e [(json-error? e) (assertion-violation 'web:post-report! "(json) cannot write it" item)])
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

(define (%check-file-name who name)
  (unless (on-main-thread?)
    (assertion-violation who "not on the main thread"))
  (unless (symbol? name)
    (assertion-violation who "not a name" name)))

(define (%path-inside who path)
  (or (and (string? path) (relative-path (split-path path)))
      (assertion-violation who "not a relative path that stays inside its folder" path)))

(define file-url
  (case-lambda
    [(name)
     (%check-file-name 'web:file-url name)
     (file-entry-url 'web:file-url name #f)]
    [(name path)
     (%check-file-name 'web:file-url name)
     (file-entry-url 'web:file-url name (%path-inside 'web:file-url path))]))

(define file-path
  (case-lambda
    [(name)
     (%check-file-name 'web:file-path name)
     (file-entry-path 'web:file-path name #f)]
    [(name path)
     (%check-file-name 'web:file-path name)
     (file-entry-path 'web:file-path name (%path-inside 'web:file-path path))]))

(define (%media-type? v)
  (define (token-char? c)
    (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9)
        (memv c '(#\! #\# #\$ #\% #\& #\' #\* #\+ #\- #\. #\^ #\_ #\` #\| #\~))))
  (define (token? s) (and (not (string=? s "")) (for-all token-char? (string->list s))))
  (and (string? v)
       (let ([parts (split-path v)])
         (and (fx= (length parts) 2) (for-all token? parts)))))

(define (publish! bytes type name)
  (unless (bytevector? bytes)
    (assertion-violation 'web:publish! "not a bytevector" bytes))
  (unless (%media-type? type)
    (assertion-violation 'web:publish! "not a media type without parameters, such as image/png" type))
  (unless (or (not name) (string? name))
    (assertion-violation 'web:publish! "not a file name or #f" name))
  (add-publication! bytes type name))

(define (withdraw! path)
  (unless (string? path)
    (assertion-violation 'web:withdraw! "not a string" path))
  (drop-publication! path))

(define (published? v) (and (string? v) (published-path? v)))

(advice-add! batch-ended
  (lambda (ended)
    (ended)
    (post-start!)
    (release-first-screens!)
    (refresh-head-files!)
    (refresh-file-entries!)
    (refresh-upload-handlers!)))

(on-exit stop-server!)
