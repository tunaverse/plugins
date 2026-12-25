#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (buffers) (files) (processes) (terminal) (terminal-test) (remote-test) (remote-test typing) (remote-test shells))

(define t (remote-test/shells:back))

(define (typing-says keys)
  (map condition-message (test-runner:reports-during (lambda () (test-user:press! keys)))))

(test "the terminal shows its last screen before its computer has answered; what is typed then is lost, and the user is told"
  (check-equal? #f (terminal:process t))
  (check (remote-test/shells:has? "\nready\n"))
  (terminal-test:show! t)
  (typing-says "x")
  (check (remote-test/typing:shown? "1 key did not reach box; C-g to type again")))

(test "the same shell goes on, and what it wrote meanwhile is shown once"
  (test-runner:wait-until (lambda () (terminal:process t)))
  (remote-test/shells:wait-until-has "\nmeanwhile\n$ ")
  (check-equal? (remote-test/shells:shell-pid) (processes:pid (terminal:process t))))

(test "nothing typed after the lost key is typed there until C-g"
  (typing-says "y")
  (timers:sleep 1.5)
  (check-equal? #f (remote-test/shells:has? "$ y"))
  (test-user:press! "C-g")
  (terminal:send! t "pwd; echo $((40 + 2))\r")
  (remote-test/shells:wait-until-has "$ pwd; echo $((40 + 2))\n/tmp\n42\n")
  (check-equal? 1 (length (filter (lambda (line) (string=? line "meanwhile")) (terminal-test:lines (terminal-test:text t)))))
  (processes:stop! (terminal:process t)))
