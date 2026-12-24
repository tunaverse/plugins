#!tuna
(plugin profiler)
(import (timings) (jobs) (hooks) (options) (plain-data)
        (only (profiler recording) make-recording make-track make-timing make-run make-sample run-batch)
        (rename (only (profiler recording) write-recording read-recording)
                (write-recording data:write-recording) (read-recording data:read-recording)))

(define (%timed-entry? v)
  (or (changeable? v) (and (pair? v) (list? v) (for-all symbol? v))))

(options:define-option timed '() (lambda (v) (and (list? v) (for-all %timed-entry? v)))
  "Changeable procedures, and module names such as (show-paren), timed while recording; a module name times every changeable procedure the module defines. Each named piece of batch-ended's advice is timed too.")

(options:define-option sampling-interval 1 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "Milliseconds between samples.")

(options:define-option kept-batches 10000 (lambda (v) (and (fixnum? v) (fx> v 0)))
  "How many batches the timeline keeps; older ones go while recording.")

(hooks:define-hook recording-ended
  "Called on the main thread after profiler:stop!, with the recording. Has no entries by default, so a recording ending opens nothing.")

(hooks:define-hook batch-recorded
  "Called after each batch while the timeline records, on the main thread, with a vector of the batch's timing and every timing that has a run in it, in the recording's form. Its entries' work is recorded as the profiler's own.")

(define %self (current-owner))

;; Everything the recorder runs while recording is inside this module, so
;; none of it is a changeable procedure: the observer advises every
;; changeable procedure, and the recorder's own calls must not reach it.
(module %recorder (%start-timeline! %start-samples! %stop-recording! %discard-recording! %recording-now
                   %recording-active? %last-recording)

  (define main-thread (get-thread-id))
  (define (on-main-thread?) (fx= (get-thread-id) main-thread))
  (define (observing?) (and timeline? (not reporting?) (on-main-thread?)))

  (define (ns t) (+ (* (time-second t) 1000000000) (time-nanosecond t)))
  (define (allocated-now) (+ (bytes-allocated) (bytes-deallocated)))

  ;;; The recording being made

  (define timeline? #f)
  (define sampling? #f)
  (define reporting? #f)
  (define making? #f)
  (define last-recording #f)

  (define origin 0)
  (define started 0)
  (define start-mark #f)
  (define own 0)
  (define next-id 0)
  (define timings-front '())
  (define timings-back '())
  (define generation 0)
  (define batches-front '())
  (define batches-back '())
  (define batch-count 0)
  (define dropped-batches 0)
  (define batch-limit 10000)
  (define tracks '())
  (define next-track 1)
  (define samples '())
  (define facts-dropped 0)
  (define keys-dropped 0)
  (define notes-unplaced 0)
  (define settings '())

  (define task-timings (make-weak-eq-hashtable))
  (define stacks (make-weak-eq-hashtable))
  (define plugin-timings (make-weak-eq-hashtable))
  (define live-jobs '())
  (define last-task #f)
  (define batch #f)
  (define idle #f)
  (define ending-task #f)

  (define interval-ms 1)
  (define last-sample-ms 0)
  (define last-sample-cpu 0)
  (define last-sample-collector 0)
  (define sampled-collection-time 0)

  (define installed '())
  (define procedure-names (make-eq-hashtable))

  ;;; The recorder's own allocation

  ;; Marks subtract what the recorder had allocated, so a run's figure
  ;; leaves the recorder out. Work nested in the recorder's, such as a task
  ;; seen while a timed call opens, is counted once, since own is set from
  ;; own0, not added to.
  (define-syntax recorder-work
    (syntax-rules ()
      [(_ (since own0) e1 e2 ...)
       (let* ([since (allocated-now)] [own0 own])
         (let ([result (let () e1 e2 ...)])
           (own-since! since own0)
           result))]))

  (define (own-since! since own0) (set! own (+ own0 (- (allocated-now) since))))

  (define-record-type mark (fields time allocated collections collection-time))

  (define (mark-from since own0)
    (make-mark (fx- (ns (current-time 'time-monotonic)) origin) (- since own0)
               (collections) (ns (current-time 'time-collector-real))))

  ;;; Timings while recording

  (define-record-type open-run (fields batch mark))

  (define-record-type entry
    (fields generation id parent track kind name source owner
            (mutable runs) (mutable facts) (mutable open) (mutable returned?) (mutable jobs)
            (mutable members) (mutable dropped?))
    (protocol
      (lambda (new)
        (lambda (generation id parent track kind name source owner facts)
          (new generation id parent track kind name source owner '() facts #f #t '() '() #f)))))

  (define (new-entry! parent track kind name source owner facts)
    (let ([e (make-entry generation next-id (and parent (entry-id parent)) track kind name source owner
               (if sampling? (cons '(disturbed . #t) facts) facts))])
      (set! next-id (fx+ next-id 1))
      (set! timings-back (cons e timings-back))
      e))

  (define (open-run! e m)
    (entry-open-set! e (make-open-run (and batch (entry-id batch)) m))
    (when batch (entry-members-set! batch (cons e (entry-members batch)))))

  (define (run-to e m)
    (let* ([o (entry-open e)] [from (open-run-mark o)] [to (or m (mark-from (allocated-now) own))])
      (make-run (open-run-batch o) (mark-time from) (and m (mark-time m))
                (- (mark-allocated to) (mark-allocated from))
                (- (mark-collections to) (mark-collections from))
                (- (mark-collection-time to) (mark-collection-time from)))))

  (define (close-run! e m)
    (when (entry-open e)
      (entry-runs-set! e (cons (run-to e m) (entry-runs e)))
      (entry-open-set! e #f)))

  ;; A timed call's winders and a job's callbacks outlive the recording
  ;; that made their entry, and ids start again at 0 in the next one, so
  ;; an entry of another recording must not be touched.
  (define (current? e)
    (and making? (eqv? (entry-generation e) generation) (not (entry-dropped? e))))

  ;;; Tasks, batches and idle intervals

  (define (stack-key t) (or t 'none))

  (define (task-entry t)
    (let ([e (and t (eq-hashtable-ref task-timings t #f))])
      (and e (not (entry-dropped? e)) e)))

  (define (innermost t)
    (let ([s (eq-hashtable-ref stacks (stack-key t) '())])
      (if (pair? s) (car s) (task-entry t))))

  (define (open-batch! m)
    (when idle (close-run! idle m) (set! idle #f))
    (set! batch (new-entry! #f 0 'batch "batch" #f #f '()))
    (entry-jobs-set! batch (map entry-id live-jobs))
    (open-run! batch m))

  (define (open-idle! m)
    (set! idle (new-entry! #f 0 'idle "idle" #f #f '()))
    (entry-jobs-set! idle (map entry-id live-jobs))
    (entry-open-set! idle (make-open-run #f m)))

  (define (close-batch! m)
    (let ([e (task-entry last-task)])
      (when e (close-run! e m)))
    (set! last-task #f)
    (set! ending-task #f)
    (let ([b batch])
      (close-run! b m)
      (set! batch #f)
      (open-idle! m)
      (set! batches-back (cons b batches-back))
      (set! batch-count (fx+ batch-count 1))
      b))

  ;; A task is seen at its first changeable call, so the main loop's work
  ;; before it falls in the idle interval before it. A task other than
  ;; batch-ended's, seen once batch-ended's has begun, means that one
  ;; paused: its batch is over.
  (define (switched! t name facts)
    (recorder-work (since own0)
      (let ([m (mark-from since own0)])
        (when (and batch ending-task (not (eq? t ending-task)))
          (close-batch! m))
        (unless batch (open-batch! m))
        (let ([e (task-entry last-task)])
          (when e (close-run! e m)))
        (let ([e (task-entry t)])
          (if e
              (open-run! e m)
              (let* ([text (format "~a" name)]
                     [e (new-entry! #f 0 'task text #f (task-owner t) (cons (cons 'origin text) facts))])
                (eq-hashtable-set! task-timings t e)
                (open-run! e m))))
        (set! last-task t))))

  (define (see! name)
    (when (observing?)
      (let ([t (current-task)])
        (unless (or (eq? t last-task) (not t))
          (switched! t name '())))))

  (define (see-with-facts! name facts)
    (when (observing?)
      (let ([t (current-task)])
        (when t
          (if (eq? t last-task)
              (let ([e (task-entry t)])
                (when e (entry-facts-set! e (append (entry-facts e) facts))))
              (switched! t name facts))))))

  (define (observer name)
    (case-lambda
      [(next) (see! name) (next)]
      [(next a) (see! name) (next a)]
      [(next a b) (see! name) (next a b)]
      [(next a b c) (see! name) (next a b c)]
      [(next . rest) (see! name) (apply next rest)]))

  ;;; Timed calls and plugin timings

  (define (push! t e)
    (let ([k (stack-key t)])
      (eq-hashtable-set! stacks k (cons e (eq-hashtable-ref stacks k '())))))

  (define (pop! t e)
    (let* ([k (stack-key t)] [s (remq e (eq-hashtable-ref stacks k '()))])
      (if (null? s) (eq-hashtable-delete! stacks k) (eq-hashtable-set! stacks k s))))

  (define (open-timing! kind name source owner facts since own0)
    (let* ([t (current-task)]
           [e (new-entry! (innermost t) 0 kind name source owner facts)])
      (push! t e)
      (open-run! e (mark-from since own0))
      (own-since! since own0)
      e))

  (define (enter! e)
    (when (current? e)
      (recorder-work (since own0)
        (push! (current-task) e)
        (open-run! e (mark-from since own0)))))

  (define (leave! e returned?)
    (when (current? e)
      (recorder-work (since own0)
        (close-run! e (mark-from since own0))
        (entry-returned?-set! e returned?)
        (pop! (current-task) e))))

  (define (procedure-name p)
    (let ([name (eq-hashtable-ref procedure-names p #f)])
      (and name (symbol->string name))))

  (define (summary v)
    (cond
      [(string? v) (list 'string (string-length v) (substring v 0 (fxmin 40 (string-length v))))]
      [(or (number? v) (symbol? v) (boolean? v) (char? v) (null? v)) v]
      [(changeable? v) (list 'procedure (procedure-name v))]
      [(procedure? v) '(procedure #f)]
      [(record? v) (list 'record (symbol->string (record-type-name (record-rtd v))))]
      [(list? v) (list 'list (length v))]
      [(pair? v) '(pair)]
      [(vector? v) (list 'vector (vector-length v))]
      [(bytevector? v) (list 'bytevector (bytevector-length v))]
      [else '(other)]))

  (define (timed-call name since own0 arguments thunk)
    (let ([e #f] [returned? #f])
      (dynamic-wind
        (lambda ()
          (see! name)
          (if e
              (enter! e)
              (set! e (open-timing! 'call name #f (current-owner)
                        (list (cons 'arguments (map summary arguments))) since own0))))
        (lambda ()
          (call-with-values thunk
            (case-lambda
              [(v) (set! returned? #t) v]
              [vs (set! returned? #t) (apply values vs)])))
        (lambda () (leave! e returned?)))))

  (define (timer name)
    (let ([text (symbol->string name)])
      (define (timing?) (observing?))
      (define-syntax timed-around
        (syntax-rules ()
          [(_ arguments call) (let* ([since (allocated-now)] [own0 own]) (timed-call text since own0 arguments (lambda () call)))]))
      (case-lambda
        [(next) (if (timing?) (timed-around '() (next)) (next))]
        [(next a) (if (timing?) (timed-around (list a) (next a)) (next a))]
        [(next a b) (if (timing?) (timed-around (list a b) (next a b)) (next a b))]
        [(next a b c) (if (timing?) (timed-around (list a b c) (next a b c)) (next a b c))]
        [(next . rest) (if (timing?) (timed-around rest (apply next rest)) (apply next rest))])))

  (define (on-observed? next) (or (observing?) (next)))

  (define (on-opened next t)
    (when (observing?)
      (let* ([since (allocated-now)] [own0 own] [name (timings:timing-name t)]
             [text (if (string? name) name (format "~a" name))])
        (see! 'timings:opened)
        (eq-hashtable-set! plugin-timings t
          (open-timing! 'plugin text (timings:timing-source t) (timings:timing-owner t) '() since own0))))
    (next t))

  ;; A timing opened before this recording began is unknown to it.
  (define (on-entered next t)
    (when (observing?)
      (let ([e (eq-hashtable-ref plugin-timings t #f)])
        (when e (see! 'timings:entered) (enter! e))))
    (next t))

  (define (on-left next t returned?)
    (when (observing?)
      (let ([e (eq-hashtable-ref plugin-timings t #f)])
        (when e (leave! e returned?))))
    (next t returned?))

  ;; A note that cannot be kept is dropped and counted, so recording never
  ;; changes what the measured code does.
  (define (on-noted next key value)
    (when (observing?)
      (recorder-work (since own0)
        (let ([e (innermost (current-task))])
          (cond
            [(not e) (set! notes-unplaced (fx+ notes-unplaced 1))]
            [(not (symbol? key)) (set! keys-dropped (fx+ keys-dropped 1))]
            [(plain-data:plain-data? value)
             (entry-facts-set! e (append (entry-facts e) (list (cons key (plain-data:copy 'timings:note value)))))]
            [else (set! facts-dropped (fx+ facts-dropped 1))]))))
    (next key value))

  ;;; Jobs

  ;; A job's run is timed whole from the main thread, where it starts and
  ;; where its end is delivered: a job's thread runs no changeable
  ;; procedure.
  (define (start-job next w given on-result on-end)
    (if (observing?)
        (let ([job-entry #f])
          (define (job-task-seen! what)
            (see-with-facts! (string-append what (entry-name job-entry)) (list (cons 'cause (entry-id job-entry)))))
          (see! 'jobs:start)
          (let* ([since (allocated-now)] [own0 own] [m (mark-from since own0)])
            (own-since! since own0)
            (let ([job (apply next w
                         (append given
                           (list
                             (lambda (v)
                               (when (and job-entry (current? job-entry)) (job-task-seen! "result of "))
                               (on-result v))
                             (lambda (ended)
                               (when (and job-entry (on-main-thread?) (current? job-entry) (entry-open job-entry))
                                 (recorder-work (since own0)
                                   (close-run! job-entry (mark-from since own0))
                                   (set! live-jobs (remq job-entry live-jobs)))
                                 (job-task-seen! "end of "))
                               (on-end ended)))))])
              (recorder-work (since own0)
                (let* ([owner (current-owner)] [name (format "~a" job)] [track next-track]
                       [e (new-entry! (innermost (current-task)) track 'job name #f owner '())])
                  (set! next-track (fx+ next-track 1))
                  (set! tracks (cons (make-track track (format "~a ~s" name owner)) tracks))
                  (entry-open-set! e (make-open-run #f m))
                  (set! job-entry e)
                  (set! live-jobs (cons e live-jobs))
                  (for-each (lambda (span) (when span (entry-jobs-set! span (cons (entry-id e) (entry-jobs span)))))
                            (list batch idle))))
              job)))
        (apply next w (append given (list on-result on-end)))))

  ;; A worker for a disk takes a path before its input. Neither is a
  ;; procedure, and jobs itself refuses a call of any other form.
  (define (on-jobs-start next w . arguments)
    (let-values ([(procedures given) (partition procedure? arguments)])
      (case (length procedures)
        [(1) (start-job next w given (car procedures) (lambda (ended) (void)))]
        [(2) (start-job next w given (car procedures) (cadr procedures))]
        [else (apply next w arguments)])))

  ;;; Batches

  ;; The batch closes as batch-ended's task ends, so what the recorder
  ;; calls after must not be seen as a new batch's work: whether the hook
  ;; has entries is asked before, and the entries run unobserved.
  ;; A batch-ended task that paused had its batch closed by the next task
  ;; seen, so it closes only the batch it began in.
  (define (on-batch-ended next)
    (let ([mine (and (observing?)
                     (begin (see! 'batch-ended) (set! ending-task (current-task)) batch))])
      (next)
      (when (and mine (observing?) (eq? batch mine))
        (let* ([report? (not (null? (hooks:entries batch-recorded)))]
             [b (recorder-work (since own0)
                  (let ([b (close-batch! (mark-from since own0))])
                    (drop-old-batches!)
                    b))])
          (when report? (report-batch! b))))))

  (define (report-batch! b)
    (recorder-work (since own0)
      (let ([e (new-entry! idle 0 'profiler "profiler:batch-recorded" #f %self '())]
            [members (unique (cons b (reverse (entry-members b))))])
        (entry-open-set! e (make-open-run #f (mark-from since own0)))
        (dynamic-wind
          (lambda () (set! reporting? #t))
          (lambda () (batch-recorded (list->vector (map plain-entry members))))
          (lambda () (set! reporting? #f)))
        (close-run! e (mark-from since own0)))))

  (define (unique es)
    (let loop ([es es] [seen '()])
      (cond
        [(null? es) (reverse seen)]
        [(memq (car es) seen) (loop (cdr es) seen)]
        [else (loop (cdr es) (cons (car es) seen))])))

  (define (all-entries)
    (append timings-front (reverse timings-back)))

  ;; Ids count up and only the oldest timings go, so the kept ones stay a
  ;; run of ids from first-id; a timing still open, or with a run in a
  ;; kept batch, stops the dropping there.
  (define (drop-old-batches!)
    (let loop ()
      (when (fx> batch-count batch-limit)
        (when (null? batches-front)
          (set! batches-front (reverse batches-back))
          (set! batches-back '()))
        (set! batches-front (cdr batches-front))
        (set! batch-count (fx- batch-count 1))
        (set! dropped-batches (fx+ dropped-batches 1))
        (loop)))
    (when (fx> dropped-batches 0)
      (when (null? batches-front)
        (set! batches-front (reverse batches-back))
        (set! batches-back '()))
      (let ([kept-from (if (pair? batches-front) (entry-id (car batches-front)) next-id)])
        (when (null? timings-front)
          (set! timings-front (reverse timings-back))
          (set! timings-back '()))
        (let loop ()
          (when (pair? timings-front)
            (let ([e (car timings-front)])
              (when (and (fx< (entry-id e) kept-from)
                         (not (entry-open e))
                         (for-all (lambda (run) (let ([b (run-batch run)]) (or (not b) (fx< b kept-from))))
                                  (entry-runs e)))
                (entry-dropped?-set! e #t)
                (set! timings-front (cdr timings-front))
                (loop))))))))

  ;;; Samples

  ;; No documented call tells where in a running task the interrupt
  ;; landed, so the frames are found below the kernel's own procedure named
  ;; timer-handler. If the kernel renames it, every sample comes out empty;
  ;; the samples test fails then.
  (define (interrupted-frames k)
    (let loop ([o (inspect/object k)] [frames '()] [below-handler? #f])
      (if (and o (eq? (o 'type) 'continuation) (fx< (length frames) 16))
          (let* ([code (o 'code)] [name (and code (code 'name))])
            (cond
              [(not below-handler?)
               (if (fx> (o 'depth) 1) (loop (o 'link) '() (equal? name "timer-handler")) '())]
              [else
               (let ([frames (cons (cons name (source-text (o 'source-object))) frames)])
                 (if (fx> (o 'depth) 1) (loop (o 'link) frames #t) (reverse frames)))]))
          (reverse frames))))

  (define (source-text s)
    (let ([s (if (procedure? s) (s 'value) s)])
      (and (source-object? s)
           (call-with-values
             (lambda () (locate-source-object-source s #t #t))
             (case-lambda
               [(path line char) (format "~a:~a" path line)]
               [() #f])))))

  ;; Ticks come only while the main thread runs code, so the time since
  ;; the last sample may hold idle time; its CPU time does not. That CPU
  ;; time holds the collections the main thread ran meanwhile, which go to
  ;; one total of their own, as Emacs's profiler counts "Automatic GC"
  ;; apart. Their real time is taken, not the collector's CPU time, since
  ;; a collection's sweeper threads count in that too.
  (define (take-sample!)
    (recorder-work (since own0)
      (let* ([at (fx- (ns (current-time 'time-monotonic)) origin)]
             [cpu (ns (current-time 'time-thread))]
             [collector (ns (current-time 'time-collector-real))]
             [spent (- cpu last-sample-cpu)]
             [collecting (min spent (- collector last-sample-collector))]
             [t (current-task)]
             [e (innermost t)]
             [frames (call/cc interrupted-frames)])
        (set! samples (cons (make-sample at (- spent collecting) (and t (task-owner t)) (and e (entry-id e)) frames)
                            samples))
        (set! sampled-collection-time (+ sampled-collection-time collecting))
        (set! last-sample-cpu cpu)
        (set! last-sample-collector collector))))

  (define (on-tick next)
    (when sampling?
      (let ([now (real-time)])
        (when (>= (- now last-sample-ms) interval-ms)
          (set! last-sample-ms now)
          (take-sample!))))
    (next))

  ;;; Starting and stopping

  (define (install! p advice)
    (call-as-owner %self (lambda () (advice-add! p advice)))
    (set! installed (cons (cons p advice) installed)))

  (define kernel-procedures
    (list (cons 'report report) (cons 'module-loaded module-loaded) (cons 'exit-anyway? exit-anyway?)))

  (define (own-module? name) (member name '((profiler) (timings))))

  (define (observed-definitions)
    (apply append (map module-definitions (remp own-module? (loaded-modules)))))

  (define (timed-table)
    (let ([table (make-eq-hashtable)])
      (for-each
        (lambda (x)
          (if (changeable? x)
              (eq-hashtable-set! table x #t)
              (for-each (lambda (d) (eq-hashtable-set! table (cdr d) #t)) (module-definitions x))))
        (timed))
      (for-each
        (lambda (change)
          (when (and (eq? (cadr change) 'advice) (changeable? (caddr change)))
            (eq-hashtable-set! table (caddr change) #t)))
        (definition-changes batch-ended))
      table))

  (define (unnamed-advice-owners)
    (fold-right
      (lambda (change owners)
        (if (and (eq? (cadr change) 'advice) (not (changeable? (caddr change))))
            (cons (car change) owners)
            owners))
      '() (definition-changes batch-ended)))

  (define (advise! table d)
    (unless (eq? (cdr d) jobs:start)
      (install! (cdr d) (if (eq-hashtable-ref table (cdr d) #f) (timer (car d)) (observer (car d))))))

  (define (on-module-loaded table)
    (lambda (next name)
      (next name)
      (unless (own-module? name)
        (for-each
          (lambda (d)
            (eq-hashtable-set! procedure-names (cdr d) (car d))
            (advise! table d))
          (module-definitions name)))))

  (define (new-recording!)
    (set! origin (ns (current-time 'time-monotonic)))
    (set! started (time-second (current-time 'time-utc)))
    (set! own 0)
    (set! next-id 0)
    (set! generation (fx+ generation 1))
    (set! timings-front '())
    (set! timings-back '())
    (set! batches-front '())
    (set! batches-back '())
    (set! batch-count 0)
    (set! dropped-batches 0)
    (set! batch-limit (kept-batches))
    (set! tracks (list (make-track 0 "main")))
    (set! next-track 1)
    (set! samples '())
    (set! sampled-collection-time 0)
    (set! facts-dropped 0)
    (set! keys-dropped 0)
    (set! notes-unplaced 0)
    (set! task-timings (make-weak-eq-hashtable))
    (set! stacks (make-weak-eq-hashtable))
    (set! plugin-timings (make-weak-eq-hashtable))
    (set! live-jobs '())
    (set! last-task #f)
    (set! batch #f)
    (set! idle #f)
    (set! ending-task #f)
    (set! settings '())
    (set! making? #t)
    (recorder-work (since own0)
      (set! start-mark (mark-from since own0))))

  (define (%start-timeline!)
    (unless (on-main-thread?) (assertion-violation 'profiler:start! "not on the main thread"))
    (when timeline? (assertion-violation 'profiler:start! "the timeline is recording"))
    (unless making? (new-recording!))
    (let ([table (timed-table)] [definitions (observed-definitions)])
      (for-each (lambda (d) (eq-hashtable-set! procedure-names (cdr d) (car d)))
                (append (list (cons 'batch-ended batch-ended) (cons 'tick tick)) kernel-procedures definitions))
      (set! settings
        (list (cons 'timed (map procedure-name (vector->list (hashtable-keys table))))
              (cons 'unnamed-advice (unnamed-advice-owners))))
      (install! timings:observed? on-observed?)
      (install! timings:opened on-opened)
      (install! timings:entered on-entered)
      (install! timings:left on-left)
      (install! timings:noted on-noted)
      (install! jobs:start on-jobs-start)
      (for-each (lambda (d) (install! (cdr d) (observer (car d)))) kernel-procedures)
      (for-each (lambda (d) (advise! table d)) definitions)
      (install! module-loaded (on-module-loaded table))
      (install! batch-ended on-batch-ended)
      (set! timeline? #t)
      (recorder-work (since own0)
        (open-idle! (mark-from since own0)))))

  (define (%start-samples!)
    (unless (on-main-thread?) (assertion-violation 'profiler:start-sampling! "not on the main thread"))
    (when sampling? (assertion-violation 'profiler:start-sampling! "samples are being taken"))
    (unless making? (new-recording!))
    (set! interval-ms (sampling-interval))
    (set! last-sample-ms (real-time))
    (set! last-sample-cpu (ns (current-time 'time-thread)))
    (set! last-sample-collector (ns (current-time 'time-collector-real)))
    (install! tick on-tick)
    (set! sampling? #t))

  (define (plain-entry e)
    (make-timing (entry-id e) (entry-parent e) (entry-track e) (entry-kind e) (entry-name e)
      (entry-source e) (entry-owner e)
      (reverse (if (entry-open e) (cons (run-to e #f) (entry-runs e)) (entry-runs e)))
      (append (entry-facts e)
              (if (entry-returned? e) '() '((returned . #f)))
              (if (and (memq (entry-kind e) '(batch idle)) (pair? (entry-jobs e)))
                  (list (cons 'jobs (reverse (entry-jobs e))))
                  '()))))

  (define (unseen)
    (append
      (list "tasks that call no changeable procedure"
            "a cancel or stop wake that runs only winders"
            "a resume of a task that has ended, which runs nothing but still makes a batch"
            "the main loop's work before a task's first changeable call, which counts as idle")
      (if (fx> facts-dropped 0) (list (format "~a notes that were not plain data" facts-dropped)) '())
      (if (fx> keys-dropped 0) (list (format "~a notes whose key was not a symbol" keys-dropped)) '())
      (if (fx> notes-unplaced 0) (list (format "~a notes outside any timing" notes-unplaced)) '())))

  (define (first-id)
    (cond
      [(pair? timings-front) (entry-id (car timings-front))]
      [(pair? timings-back) (entry-id (car (last-pair timings-back)))]
      [else next-id]))

  (define (%recording-now)
    (and making?
         (recorder-work (since own0)
           (let ([m (mark-from since own0)] [from start-mark])
             (make-recording started (mark-time m)
               (cons (cons 'sampling-interval (and (or sampling? (pair? samples)) interval-ms)) settings)
               (reverse tracks)
               (first-id)
               (list->vector (map plain-entry (all-entries)))
               (reverse samples)
               (list (cons 'allocated (- (mark-allocated m) (mark-allocated from)))
                     (cons 'collections (- (mark-collections m) (mark-collections from)))
                     (cons 'collection-time (- (mark-collection-time m) (mark-collection-time from)))
                     (cons 'own-allocation own)
                     (cons 'dropped-batches dropped-batches)
                     (cons 'sampled-collection-time sampled-collection-time))
               (unseen))))))

  (define (%recording-active?) (or timeline? sampling?))

  (define (%last-recording) last-recording)

  (define (%stop-recording!)
    (unless (on-main-thread?) (assertion-violation 'profiler:stop! "not on the main thread"))
    (for-each (lambda (i) (advice-remove! (car i) (cdr i))) installed)
    (set! installed '())
    (let ([r (%recording-now)])
      (set! timeline? #f)
      (set! sampling? #f)
      (set! making? #f)
      (set! task-timings (make-weak-eq-hashtable))
      (set! stacks (make-weak-eq-hashtable))
      (set! plugin-timings (make-weak-eq-hashtable))
      (set! timings-front '())
      (set! timings-back '())
      (set! batches-front '())
      (set! batches-back '())
      (set! samples '())
      (set! live-jobs '())
      (set! batch #f)
      (set! idle #f)
      (set! last-task #f)
      (set! ending-task #f)
      (when r (set! last-recording r))
      r))

  (define (%discard-recording!)
    (%stop-recording!)
    (set! last-recording #f)))

(import %recorder)

(define (start!)
  "Starts the timeline, into a new recording unless samples are being taken. The previous recording stays until this one stops. Raises if the timeline is recording."
  (%start-timeline!))

(define (start-sampling!)
  "Starts taking main-thread stacks every profiler:sampling-interval milliseconds into the recording being made, starting one if none is. Raises if samples are being taken."
  (%start-samples!))

(define (stop!)
  "Stops the timeline and the samples and removes the profiler's advice; what they recorded becomes the recording profiler:recording returns, which profiler:recording-ended is then called with."
  (when (%recording-active?)
    (recording-ended (%stop-recording!))))

(define (reset!)
  "Stops recording and discards the recording."
  (%discard-recording!))

(define (recording?)
  "Returns #t while the timeline or the samples are being recorded."
  (%recording-active?))

(define (recording)
  "Returns the last recording, or a copy of the one being made so far, or #f when there is none. The value is plain data, read with (profiler recording)."
  (or (%recording-now) (%last-recording)))

(define (write-recording! path)
  "Writes profiler:recording to the file at path as Scheme data, replacing the file. Raises when there is no recording."
  (unless (string? path) (assertion-violation 'profiler:write-recording! "not a string" path))
  (let ([r (recording)])
    (unless r (assertion-violation 'profiler:write-recording! "there is no recording"))
    (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
      (lambda (port) (data:write-recording r port)))))

(define (read-recording path)
  "Returns the recording written to the file at path."
  (unless (string? path) (assertion-violation 'profiler:read-recording "not a string" path))
  (call-with-input-file path data:read-recording))
