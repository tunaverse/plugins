#!tuna
(plugin test-remote)
(import (jobs) (paths) (tables) (plugins) (only (plugins files) runtime-folder) (only (store) make-folders!))

;; What a program that has a holder there keeps in /tmp on a real one.
(define %sockets (string-append (runtime-folder) "/" (plugins:instance-key)))
(define (%start-job name job on-value on-end)
  (unless (string=? name "self")
    (error 'test-remote (format "no pretend computer is called ~a; use ~a" name (there "/"))))
  (let-values ([(imports source names input may-run-late?) (apply values (vector->list job))])
    (let ([run (eval (if (null? imports) source `(let () (import ,@imports) ,source)) (scheme-environment))]
          [inputs '()] [mutex (make-mutex)] [wake (make-condition)] [refuses? #f])
      (define owner (current-owner))
      ;; A body may emit from a thread of its own, which has no owner.
      (define (emit v) (call-as-owner owner (lambda () (spawn-task (lambda (restore) (on-value v))))))
      (define receive
        (case-lambda
          [() (receive-until #f)]
          [(seconds)
           (let ([ns (exact (round (* seconds 1000000000)))])
             (receive-until (add-duration (current-time 'time-utc)
                              (make-time 'time-duration (remainder ns 1000000000) (quotient ns 1000000000)))))]))
      (define (receive-until until)
        (with-mutex mutex
          (let wait ()
            (cond
              [(pair? inputs)
               (let ([v (car inputs)])
                 (set! inputs (cdr inputs))
                 v)]
              [(condition-wait wake mutex until) (wait)]
              [else (eof-object)]))))
      (define (run-to-end)
        (guard (c [#t c])
          (if (fxlogbit? 4 (procedure-arity-mask run))
              (run names input emit receive)
              (run names input emit))
          #f))
      (let ([task (fork-task
                    (lambda (restore)
                      (let ([ended 'stopped])
                        (dynamic-wind
                          void
                          (lambda () (set! ended (run-to-end)))
                          (lambda () (spawn-task (lambda (restore) (on-end ended))))))))])
        (values
          (lambda (v age on-lost)
            (when (and on-lost (>= age jobs:late-after)) (set! refuses? #t))
            (cond
              [(and on-lost refuses?) (spawn-task (lambda (restore) (on-lost (jobs:loss not-done))))]
              [(or (not age) (< age jobs:late-after))
               (with-mutex mutex
                 (set! inputs (append inputs (list v)))
                 (condition-signal wake))]))
          (lambda () (stop-task task))
          (lambda () (set! refuses? #f)))))))

(define (there path)
  (unless (string=? (paths:computer path) "/")
    (assertion-violation 'test-remote:there "not a path on this computer" path))
  (string-append "/test:self:" path))

(make-folders! %sockets #o700)
(putenv "TUNA_TMPDIR" %sockets)

(tables:set! jobs:computers "test" %start-job)
;; A holder whose folder is gone ends.
(on-exit (lambda () (system (format "rm -rf '~a'" %sockets))))
