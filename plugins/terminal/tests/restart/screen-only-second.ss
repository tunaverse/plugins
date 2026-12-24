#!tuna
(import (tuna) (test) (test-runner) (processes) (terminal) (terminal-test) (terminal-test reporting))

(test "a terminal saved as a screen alone comes back with its program, its screen and its title; its program's reports are kept from then on"
  (let ([shell (terminal-test:running "old shell")] [program (terminal-test:running "old program")] [ids (call-with-input-file "ids" read)])
    (for-each
      (lambda (t id)
        (test-runner:wait-until (lambda () (processes:pid (terminal:process t))))
        (check-equal? id (list (processes:id (terminal:process t)) (processes:pid (terminal:process t))))
        (check-equal? '("from the file") (terminal-test:screen-lines t))
        (check-equal? '("kept" #f ()) (list (terminal:title t) (terminal:title-time t) (terminal:reports t))))
      (list shell program) ids)
    (check-equal? '(#f #f #f) (list (terminal:command shell) (terminal:command-time shell) (terminal:tells-commands? shell)))
    (check-equal? "sh -c 'stty raw -echo; printf '\\''the program wrote this'\\''; exec cat'" (terminal:command program))
    (check (<= 0 (- (time-second (current-time 'time-utc)) (time-second (terminal:command-time program))) 120))
    (for-each
      (lambda (t)
        (terminal-test/reporting:say! t (terminal-test/reporting:state "blocked"))
        (check-equal? '((#f . blocked)) (terminal-test/reporting:states t)))
      (list shell program))))
