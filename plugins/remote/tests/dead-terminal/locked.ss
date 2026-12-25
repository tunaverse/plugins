#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (processes) (terminal) (terminal-test) (remote-test) (remote-test typing) (remote-test shells))

(define t (remote-test/shells:back))

(test "a terminal that was locked as its Tuna died is locked after the restart, says why, and goes on after C-g"
  (terminal-test:show! t)
  (remote-test/typing:wait-until-shown "2 keys did not reach box; C-g to type again")
  (test-runner:wait-until (lambda () (terminal:process t)))
  (test-runner:reports-during (lambda () (test-user:press! "c") (timers:sleep 1.5)))
  (check (remote-test/typing:shown? "2 keys did not reach box; C-g to type again"))
  (check-equal? #f (remote-test/shells:has? "$ c"))
  (test-user:press! "C-g")
  (check-equal? #f (remote-test/typing:shown? "did not reach box"))
  (terminal:send! t "echo $((40 + 2))\r")
  (remote-test/shells:wait-until-has "$ echo $((40 + 2))\n42\n")
  (processes:stop! (terminal:process t)))
