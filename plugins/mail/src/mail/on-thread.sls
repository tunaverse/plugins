#!tuna
(plugin (mail on-thread))

;; A raise in a task is reported where it ends, and again by whoever
;; handles it, so a task's raise is carried back to the caller as a value.
(define (caught thunk)
  (guard (c [#t (cons 'raised c)])
    (call-with-values thunk (lambda results (cons 'returned results)))))

;; For what waits on the disk, or takes long, which must not hold the main
;; thread.
(define (call thunk)
  (unless (procedure? thunk) (assertion-violation 'mail/on-thread:call "not a procedure" thunk))
  (let-values ([(how detail) (join-task (fork-task (lambda (restore) (caught thunk))))])
    (cond
      [(not (eq? how 'returned)) (error 'mail (format "the work was ~a" how))]
      [(eq? (caar detail) 'raised) (raise (cdar detail))]
      [else (apply values (cdar detail))])))
