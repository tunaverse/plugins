#!tuna
(import (test-runner) (processes) (terminal) (terminal-test) (terminal-test told))

(define shell (terminal:start #f #f "old shell"))
(define program (terminal:start (terminal:shell) #f "old program"))
(for-each (lambda (t) (terminal-test:wait-for t "the program wrote this")) (list shell program))
(terminal-test/told:wait-for-entries! 2)
(call-with-output-file "ids"
  (lambda (p) (write (map (lambda (t) (list (processes:id (terminal:process t)) (processes:pid (terminal:process t)))) (list shell program)) p)))
