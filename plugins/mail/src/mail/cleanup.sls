#!tuna
(plugin (mail cleanup))

;; A stop runs winders and no handler. A winder also runs at each pause of
;; a main-thread task, after which the task goes on, and once more when a
;; condition no guard takes is raised again, so cleanup may run twice.
(define (after thunk cleanup)
  (unless (procedure? thunk) (assertion-violation 'mail/cleanup:after "not a procedure" thunk))
  (unless (procedure? cleanup) (assertion-violation 'mail/cleanup:after "not a procedure" cleanup))
  (let ([task (current-task)])
    (dynamic-wind void thunk (lambda () (unless (memq (task-state task) '(paused woken)) (cleanup))))))
