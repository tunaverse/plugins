#!tuna
(import (tuna) (test) (test-runner) (terminal) (terminal-test) (terminal-test reporting))

(test "where output was lost, what a running program told is dropped, and the shell tells no command until its next mark"
  (let ([shell (terminal-test:running "*terminal*")] [speaker (terminal-test:running "speaker")])
    (terminal-test/reporting:wait-for-states speaker '())
    (test-runner:wait-for-value '(#f #f #f)
      (lambda () (list (terminal:command shell) (terminal:command-time shell) (terminal:tells-commands? shell))))
    (check-equal? "sh -c 'stty raw -echo; printf ready; exec cat'" (terminal:command speaker))
    (terminal:send! shell "\x3;")
    (test-runner:wait-until (lambda () (terminal:tells-commands? shell)))
    (check-equal? #f (terminal:command shell))))
