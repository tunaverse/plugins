#!tuna
(import (tuna) (test) (test-runner) (buffers) (processes) (terminal) (terminal-test))

(test "a shell that an older Tuna started shows its last screen and what ends it, and no second shell starts"
  (terminal-test:running "*sleep*")
  (let ([t (buffers:find "*terminal*")])
    (terminal-test:wait-for t "[Started by an older Tuna; processes:stop-held ends it.]")
    (check (terminal-test:screen-has? t "\n30\n"))
    (check-equal? #f (terminal:process t))
    (check-equal? '("*sleep*" "*terminal*") (list-sort string<? (map buffers:name (filter terminal:terminal? (buffers:all)))))))
