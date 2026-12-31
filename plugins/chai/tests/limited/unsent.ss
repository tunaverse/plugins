#!tuna
(import (tuna) (chai-test) (agents launchers) (chai client) (chai))

(chai-test:join-unconfigured!)

;; Tuna ends before Chai, which is not set up here, has the session.
(spawn-task
  (lambda (restore)
    (guard (c [#t (void)])
      ((agents/launchers:launcher-start! (agents/launchers:launcher-of 'chai)) (chai-test:work) "Job" "hello" #f #f 'read-only void void))))
(chai-test:waiting-for (lambda () (pair? (chai/client:chats))))
