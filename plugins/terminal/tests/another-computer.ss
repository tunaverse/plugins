#!tuna
(import (tuna) (test) (buffers) (processes) (terminal) (test-remote))

(test "a terminal in a folder on another computer is refused and leaves no buffer"
  (let* ([there (test-remote:there (string-append (getenv "HOME") "/"))] [before (map buffers:name (buffers:all))])
    (check-equal? (string-append "A terminal, not yet on another computer: " there)
      (guard (c [#t (condition-message c)]) (terminal:start #f (processes:options [directory there]))))
    (check-equal? before (map buffers:name (buffers:all)))))
