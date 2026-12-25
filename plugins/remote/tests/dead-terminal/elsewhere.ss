#!tuna
(import (tuna) (test) (test-runner) (processes) (terminal) (terminal-test) (remote-test) (remote-test shells))

(define t (remote-test/shells:back))

(test "a shell whose holder does not answer shows its last screen and says so"
  (remote-test/shells:wait-until-has "[on ssh:box: another Tuna has the program, or its holder does not answer]\n[The next start of Tuna asks again.]")
  (check (remote-test/shells:has? "\nready\n"))
  (check-equal? #f (terminal:process t)))
