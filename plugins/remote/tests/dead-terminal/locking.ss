#!tuna
(import (tuna) (test-runner) (timers) (terminal) (terminal-test) (remote-test) (remote-test typing) (remote-test shells))

(define t (remote-test/typing:start #f))
(terminal-test:wait-for t "$ ")
(terminal:send! t "echo rea''dy\r")
(terminal-test:wait-for t "\nready\n$ ")
(terminal-test:show! t)
(remote-test/typing:cut! 12)
(remote-test/typing:type! "a" "b")
(remote-test/typing:wait-until-shown "2 keys did not reach box; C-g to type again")
(test-runner:wait-until (lambda () (pair? (remote-test/shells:files-with "(key . not-done) (key . not-done)"))))
(remote-test/shells:save-and-die! t "ready")
