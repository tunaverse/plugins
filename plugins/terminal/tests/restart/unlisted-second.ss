#!tuna
(import (tuna) (test) (test-runner) (terminal) (terminal-test))

(test "a shell taken back without its saved entry tells its commands by its marks; another program is its terminal's own"
  (let ([shell (terminal-test:running "*bash*")] [program (terminal-test:running "*sleep*")])
    (test-runner:wait-for-value "sleep 600" (lambda () (terminal:command shell)))
    (terminal:send! shell "\x3;")
    (test-runner:wait-for-value '(#f #f #t)
      (lambda () (list (terminal:command shell) (terminal:command-time shell) (terminal:tells-commands? shell))))
    (check-equal? "sleep 601" (terminal:command program))))
