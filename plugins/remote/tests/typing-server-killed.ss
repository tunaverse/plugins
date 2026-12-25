#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (web) (tables) (files) (buffers) (processes) (terminal) (terminal-test) (processes-test holding)
        (remote-test) (remote-test typing))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(test "a key on its way when the server there is killed may or may not have come, which the user is told, and nothing follows it"
  (remote-test/typing:keeper! "killed")
  (remote-test/typing:type! "a")
  (test-runner:wait-until (lambda () (string=? "a" (remote-test/typing:reached "killed"))))
  ;; For the server to say that it has "a".
  (timers:sleep .5)
  (remote-test:signal-server! "-STOP")
  (remote-test/typing:type! "b")
  (timers:sleep 1)
  (test-runner:reports-during
    (lambda ()
      (remote-test:kill-server!)
      (remote-test/typing:wait-until-shown "1 key may not have reached box; C-g to type again")
      (remote-test/typing:type! "c")
      (timers:sleep 3)))
  (check-equal? "a" (remote-test/typing:reached "killed"))
  (remote-test/typing:go-on!)
  (remote-test/typing:type! "d")
  (test-runner:wait-until (lambda () (string=? "ad" (remote-test/typing:reached "killed"))) (lambda () (remote-test/typing:reached "killed"))))

(test "a key typed in the cut after the server was killed, before the terminal is joined again, grows old as well"
  (remote-test/typing:keeper! "second")
  (remote-test:ssh-first! "sleep 12")
  (test-runner:reports-during
    (lambda ()
      (remote-test:kill-server!)
      (timers:sleep 1)
      (remote-test/typing:type! "a")
      (remote-test/typing:wait-until-shown "1 key did not reach box; C-g to type again")
      (remote-test/typing:mend!)))
  (timers:sleep 1)
  (check-equal? "" (remote-test/typing:reached "second"))
  (remote-test/typing:go-on!)
  (remote-test/typing:type! "b")
  (test-runner:wait-until (lambda () (string=? "b" (remote-test/typing:reached "second"))) (lambda () (remote-test/typing:reached "second"))))

(remote-test:clean-up! (getenv "HOME"))
