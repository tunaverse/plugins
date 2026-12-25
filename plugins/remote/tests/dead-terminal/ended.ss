#!tuna
(import (tuna) (test) (test-runner) (timers) (buffers) (processes) (terminal) (terminal-test) (remote-test) (remote-test shells))

(define t (remote-test/shells:back))

(test "a shell that ended meanwhile shows its last screen and that it ended, and no other starts by itself; terminal:open starts one there in its place"
  (remote-test/shells:wait-until-has "\nlast words\n")
  (remote-test/shells:wait-until-has "[The shell ended.]")
  (timers:sleep 1)
  (check-equal? 3 (processes:status (terminal:process t)))
  (check (eq? t (remote-test/shells:open!)))
  (test-runner:wait-until (lambda () (let ([p (terminal:process t)]) (and p (not (processes:status p))))))
  (terminal-test:wait-for t "$ ")
  (terminal:send! t "echo $((40 + 2))\r")
  (terminal-test:wait-for t "\n42\n")
  (check (remote-test/shells:has? "\nlast words\n"))
  (processes:stop! (terminal:process t)))
