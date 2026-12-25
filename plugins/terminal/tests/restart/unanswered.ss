#!tuna
(import (tuna) (test) (test-runner) (buffers) (processes) (terminal) (terminal-test))

(test "a shell whose holder does not answer shows its last screen and says so, and no second shell starts"
  (terminal-test:running "*sleep*")
  (let ([t (buffers:find "*terminal*")])
    (terminal-test:wait-for t "[Another Tuna has it, or its holder does not answer.]")
    (check (terminal-test:screen-has? t "\n30\n"))
    (check-equal? #f (terminal:process t))
    (check-equal? '("*sleep*" "*terminal*") (list-sort string<? (map buffers:name (filter terminal:terminal? (buffers:all)))))))
