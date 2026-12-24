#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (plain-data) (jobs) (timings) (profiler) (profiler recording) (profiler-test))

(define (timings-of r) (vector->list (recording-timings r)))

(define (of-kind r kind) (filter (lambda (t) (eq? (timing-kind t) kind)) (timings-of r)))

(define (named r kind name)
  (filter (lambda (t) (and (eq? (timing-kind t) kind) (equal? (timing-name t) name))) (timings-of r)))

(define (the-one ts)
  (check-equal? 1 (length ts))
  (car ts))

(define (batches-of t) (map run-batch (timing-runs t)))

(define (as-owner owner thunk)
  (call-as-owner owner (lambda () (spawn-task (lambda (restore) (thunk))))))

(define (recorded thunk)
  (profiler:start!)
  (thunk)
  (profiler:stop!)
  (profiler:recording))

(test "each task is named by its owner and the changeable procedure it was first seen in, in the batch it ran in"
  (let ([r (recorded
             (lambda ()
               (as-owner '(alpha) (lambda () (profiler-test:work 1)))
               (test-runner:wait-for-batch)
               (as-owner '(beta) (lambda () (profiler-test:outer 1)))
               (test-runner:wait-for-batch)))])
    (let ([alpha (the-one (filter (lambda (t) (equal? '(alpha) (timing-owner t))) (of-kind r 'task)))]
          [beta (the-one (filter (lambda (t) (equal? '(beta) (timing-owner t))) (of-kind r 'task)))])
      (check-equal? "profiler-test:work" (timing-name alpha))
      (check-equal? "profiler-test:work" (timing-fact alpha 'origin #f))
      (check-equal? "profiler-test:outer" (timing-name beta))
      (check (not (equal? (batches-of alpha) (batches-of beta))))
      (for-each
        (lambda (b) (check-equal? 'batch (timing-kind (recording-timing r b))))
        (append (batches-of alpha) (batches-of beta))))
    (check (pair? (of-kind r 'idle)))
    (check (plain-data:plain-data? r))))

(test "a task that pauses and resumes is one timing with a run in each batch"
  (let* ([resume! #f]
         [r (recorded
              (lambda ()
                (as-owner '(sleeper)
                  (lambda ()
                    (profiler-test:work 1)
                    (suspend (lambda (resume) (set! resume! resume)))
                    (profiler-test:work 2)))
                (test-runner:wait-for-batch)
                (resume! void)
                (test-runner:wait-for-batch)))])
    (let ([t (the-one (filter (lambda (t) (equal? '(sleeper) (timing-owner t))) (of-kind r 'task)))])
      (check-equal? 2 (length (timing-runs t)))
      (check (not (apply eqv? (batches-of t)))))))

(test "a job is timed on a track of its own, and the task that delivers its result names it as the cause"
  (let* ([ended? #f]
         [r (recorded
              (lambda ()
                (as-owner '(asker)
                  (lambda ()
                    (jobs:start profiler-test:echo 5 (lambda (v) (profiler-test:work v)) (lambda (how) (set! ended? #t)))))
                (test-runner:wait-until (lambda () ended?))
                (test-runner:wait-for-batch)))])
    (let* ([job (the-one (of-kind r 'job))]
           [result (the-one (named r 'task "result of #<job echo>"))])
      (check-equal? "#<job echo>" (timing-name job))
      (check-equal? '(asker) (timing-owner job))
      (check (not (eqv? 0 (timing-track job))))
      (check (member (timing-track job) (map track-id (recording-tracks r))))
      (check-equal? (timing-id job) (timing-fact result 'cause #f))
      (check-equal? (timing-id job) (timing-fact (the-one (named r 'task "end of #<job echo>")) 'cause #f))
      (check (run-end (car (timing-runs job)))))))

(test "a job of a worker for a disk, which takes a path besides, is timed too"
  (let* ([told '()] [tell! (lambda (v) (set! told (cons v told)))]
         [r (recorded
              (lambda ()
                (jobs:start profiler-test:echo-name "/a" #f tell!)
                (jobs:start profiler-test:echo-name "/b" #f tell! tell!)
                (test-runner:wait-until (lambda () (= 3 (length told))))
                (test-runner:wait-for-batch)))])
    (check-equal? #t (and (member "/a" told) (member "/b" told) (memq #f told) #t))
    (check-equal? '("#<job echo-name>" "#<job echo-name>") (map timing-name (of-kind r 'job)))))

(test "a plugin timing whose body pauses has a run in each batch it ran in, under its task"
  (let* ([resume! #f]
         [r (recorded
              (lambda ()
                (as-owner '(waiter) (lambda () (profiler-test:paused-timing (lambda (resume) (set! resume! resume)))))
                (test-runner:wait-for-batch)
                (resume! void)
                (test-runner:wait-for-batch)))])
    (let ([t (the-one (named r 'plugin "paused"))])
      (check-equal? 'plugin (timing-kind t))
      (check-equal? 2 (length (timing-runs t)))
      (check (not (apply eqv? (batches-of t))))
      (check-equal? '(waiter) (timing-owner (recording-timing r (timing-parent t))))
      (check (string? (timing-source t))))))

(test "timed procedures nest under their caller, with self time apart from what they enclose"
  (options:set! profiler:timed (list profiler-test:outer profiler-test:inner))
  (let ([r (recorded (lambda () (as-owner '(caller) (lambda () (profiler-test:outer 3))) (test-runner:wait-for-batch)))])
    (options:unset! profiler:timed)
    (let ([outer (the-one (named r 'call "profiler-test:outer"))] [inner (the-one (named r 'call "profiler-test:inner"))])
      (check-equal? 'call (timing-kind outer))
      (check-equal? (timing-id outer) (timing-parent inner))
      (check-equal? '(3) (timing-fact outer 'arguments #f))
      (check-equal? (- (timing-duration outer) (timing-duration inner)) (timing-self-time r outer #f))
      (check (>= (timing-self-time r outer #f) 0))
      (check-equal? '(caller) (timing-owner (recording-timing r (timing-parent outer)))))))

(test "a note of plain data is a fact of the innermost timing; one that is not is dropped and counted"
  (let ([r (recorded
             (lambda ()
               (as-owner '(noter)
                 (lambda ()
                   (timings:with "noted"
                     (timings:note 'lines 104)
                     (timings:note 'lines 105)
                     (timings:note 'handler car))))
               (test-runner:wait-for-batch)))])
    (let ([t (the-one (named r 'plugin "noted"))])
      (check-equal? '((lines . 104) (lines . 105)) (timing-facts t)))
    (check (member "1 notes that were not plain data" (recording-unseen r)))))

(define (every-change)
  (map (lambda (d) (definition-changes (cdr d)))
       (append (list (cons 'tick tick) (cons 'batch-ended batch-ended) (cons 'report report)
                     (cons 'module-loaded module-loaded) (cons 'exit-anyway? exit-anyway?))
               (apply append (map module-definitions (loaded-modules))))))

(test "after profiler:stop!, every procedure is as before and a timing still open leaves nothing behind"
  (let ([before (every-change)] [resume! #f])
    (profiler:start!)
    (profiler:start-sampling!)
    (as-owner '(open) (lambda () (profiler-test:paused-timing (lambda (resume) (set! resume! resume)))))
    (test-runner:wait-for-batch)
    (profiler:stop!)
    (check (not (profiler:recording?)))
    (check (not (timings:observed?)))
    (check-equal? before (every-change))
    (resume! void)
    (test-runner:wait-for-batch)
    (let ([t (the-one (named (profiler:recording) 'plugin "paused"))])
      (check-equal? 1 (length (timing-runs t))))))

(test "profiler:recording-ended is called with the recording, and profiler:reset! discards it"
  (let ([ended '()])
    (define (keep r) (set! ended (cons r ended)))
    (hooks:add! profiler:recording-ended keep)
    (let ([r (recorded (lambda () (test-runner:wait-for-batch)))])
      (check-equal? (list r) ended))
    (hooks:remove! profiler:recording-ended keep)
    (profiler:reset!)
    (check (not (profiler:recording)))))

(test "a recording made with no interface loaded reads back equal after write and read"
  (let ([r (recorded (lambda () (as-owner '(alpha) (lambda () (profiler-test:outer 1))) (test-runner:wait-for-batch)))]
        [path (string-append (getenv "HOME") "/profile.ss")])
    (check (recording? r))
    (check (plain-data:plain-data? r))
    (profiler:write-recording! path)
    (check-equal? r (profiler:read-recording path))
    (let-values ([(port text) (open-string-output-port)])
      (write-recording r port)
      (check-equal? r (read-recording (open-string-input-port (text)))))))

(test "the recording leaves the profiler's own allocation out and says how much it was"
  (let ([r (recorded (lambda () (as-owner '(alpha) (lambda () (profiler-test:work 1))) (test-runner:wait-for-batch)))])
    (check (> (cdr (assq 'own-allocation (recording-totals r))) 0))
    (check (>= (cdr (assq 'allocated (recording-totals r))) 0))))

(test "samples are kept while a task spins, with the frames it was interrupted in"
  (profiler:start-sampling!)
  (as-owner '(spinner) (lambda () (profiler-test:spin 100)))
  (test-runner:wait-for-batch)
  (profiler:stop!)
  (let* ([r (profiler:recording)] [samples (recording-samples r)])
    (check (> (length samples) 10))
    (check (exists (lambda (s) (equal? '(spinner) (sample-owner s))) samples))
    (check (exists (lambda (s) (assoc "profiler-test:spin" (sample-frames s))) samples))
    (check (for-all (lambda (s) (>= (sample-weight s) 0)) samples))
    (check (>= (cdr (assq 'sampled-collection-time (recording-totals r))) 0))))

(test "every sample has frames, so the kernel's interrupt handler is still found by its name, timer-handler"
  (profiler:start-sampling!)
  (as-owner '(spinner) (lambda () (profiler-test:spin 50)))
  (test-runner:wait-for-batch)
  (profiler:stop!)
  (let ([samples (recording-samples (profiler:recording))])
    (check (pair? samples))
    (check (for-all (lambda (s) (pair? (sample-frames s))) samples))))

(test "profiler:batch-recorded gets each batch's timings, batch first, and its entries' work opens no batch"
  (let ([got '()])
    (define (keep timings) (set! got (cons timings got)) (profiler-test:work 1))
    (hooks:add! profiler:batch-recorded keep)
    (let ([r (recorded (lambda () (as-owner '(alpha) (lambda () (profiler-test:work 1))) (test-runner:wait-for-batch)))])
      (hooks:remove! profiler:batch-recorded keep)
      (check (pair? got))
      (for-each (lambda (v) (check-equal? 'batch (timing-kind (vector-ref v 0)))) got)
      (for-each (lambda (t) (check-equal? 1 (length (timing-runs t)))) (named r 'task "batch-ended"))
      (check-equal? '((alpha)) (map timing-owner (named r 'task "profiler-test:work"))))))

(test "a timed call paused across profiler:stop! and a new start! touches nothing of the new recording"
  (options:set! profiler:timed (list profiler-test:paused-call))
  (let ([resume! #f])
    (profiler:start!)
    (as-owner '(straddler) (lambda () (profiler-test:paused-call (lambda (resume) (set! resume! resume)))))
    (test-runner:wait-for-batch)
    (profiler:stop!)
    (profiler:start!)
    (resume! void)
    (test-runner:wait-for-batch)
    (profiler:stop!)
    (options:unset! profiler:timed)
    (let* ([r (profiler:recording)] [after (the-one (named r 'plugin "after"))])
      (check (null? (named r 'call "profiler-test:paused-call")))
      (check-equal? '(straddler) (timing-owner (recording-timing r (timing-parent after))))
      (check-equal? 'task (timing-kind (recording-timing r (timing-parent after)))))))

(test "a job that outlives its recording names nothing in the next one"
  (let ([job #f] [got #f])
    (profiler:start!)
    (as-owner '(asker)
      (lambda ()
        (set! job (jobs:start profiler-test:echoes 1 (lambda (v) (set! got v) (profiler-test:work v))))))
    (test-runner:wait-until (lambda () (eqv? got 1)))
    (profiler:stop!)
    (profiler:start!)
    (jobs:send! job 2)
    (test-runner:wait-until (lambda () (eqv? got 2)))
    (test-runner:wait-for-batch)
    (profiler:stop!)
    (jobs:stop! job)
    (let ([r (profiler:recording)])
      (check (null? (of-kind r 'job)))
      (check (null? (filter (lambda (t) (timing-fact t 'cause #f)) (timings-of r))))
      (check-equal? '((asker)) (map timing-owner (named r 'task "profiler-test:work"))))))
