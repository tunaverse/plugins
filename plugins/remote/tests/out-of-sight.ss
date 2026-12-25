#!tuna
(import (tuna) (test) (test-runner) (timers) (buffers) (processes) (terminal) (terminal-test) (remote-test) (remote-test typing) (remote-test shells) (processes-test holding))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(test "a shell whose holder is slow to answer after its server died is not taken for ended: its terminal stays, says so, and is asked about at the next start"
  (let* ([t (remote-test/typing:keeper! "slow")] [holder (processes-test/holding:parent (processes:pid (terminal:process t)))] [id (terminal:program-id t)])
    (processes-test/holding:stop-until-continued! holder)
    (test-runner:reports-during
      (lambda ()
        (remote-test:kill-server!)
        (test-runner:wait-until (lambda () (processes:status (terminal:process t))))))
    (processes-test/holding:continue! holder)
    (check (buffers:live? t))
    (terminal-test:wait-for t "or its holder does not answer]\n[The next start of Tuna asks again.]")
    (check-equal? id (terminal:program-id t))
    (check (pair? (remote-test/shells:files-with id)))
    (buffers:kill! t)))

(remote-test:clean-up! (getenv "HOME"))
