#!tuna
(plugin (activities on-thread))

;; For what waits on the disk or takes long, which must not hold the main
;; thread. A task's raise is reported where it ends and again by whoever
;; handles it, so it is carried back to the caller as a value.
(define (call thunk)
  "Calls THUNK on a thread of its own, pausing the calling task, and returns its values or raises what it raised."
  (unless (procedure? thunk) (assertion-violation 'activities/on-thread:call "not a procedure" thunk))
  (let-values ([(how detail)
                (join-task
                  (fork-task
                    (lambda (restore)
                      (guard (c [(not (warning-only? c)) (cons 'raised c)])
                        (call-with-values thunk (lambda results (cons 'returned results)))))))])
    (cond
      [(not (eq? how 'returned)) (errorf 'activities "the work was ~a" how)]
      [(eq? (car (car detail)) 'raised) (raise (cdr (car detail)))]
      [else (apply values (cdr (car detail)))])))
