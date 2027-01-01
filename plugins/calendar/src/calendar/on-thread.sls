#!tuna
(plugin (calendar on-thread))

;; A stop runs winders and no handler, and a winder also runs at each pause of
;; a main-thread task, after which the task goes on.
(define (after thunk cleanup)
  "Calls THUNK, then CLEANUP however THUNK ends, a stop included; CLEANUP may run twice."
  (let ([task (current-task)])
    (dynamic-wind void thunk (lambda () (unless (memq (task-state task) '(paused woken)) (cleanup))))))
