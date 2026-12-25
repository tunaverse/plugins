#!tuna
(import (tuna) (test) (test-runner) (remote-test) (remote-test homes) (processes-test holding))

(test "a shell on another computer comes back when the configuration pauses before the plugin that reaches its computer has loaded"
  (let ([home (remote-test/homes:made "late")])
    (remote-test/homes:dies "dead-terminal/working.ss" home)
    (test-runner:make-home! home "dead-terminal/late-init.ss")
    (remote-test/homes:passes "dead-terminal/back.ss" home)
    (remote-test:clean-up! home)))

(test "a shell whose holder does not answer one Tuna comes back with the next"
  (let ([home (remote-test/homes:made "elsewhere")])
    (remote-test/homes:dies "dead-terminal/working.ss" home)
    (let ([holder (processes-test/holding:parent (string->number (remote-test/homes:kept home "shell-pid")))])
      (processes-test/holding:stop-until-continued! holder)
      (remote-test/homes:passes "dead-terminal/elsewhere.ss" home)
      (processes-test/holding:continue! holder))
    (remote-test/homes:passes "dead-terminal/back.ss" home)
    (remote-test:clean-up! home)))

(test "a terminal is locked after a restart when keys had been lost before it"
  (let ([home (remote-test/homes:made "locked")])
    (remote-test/homes:dies "dead-terminal/locking.ss" home)
    (remote-test/homes:passes "dead-terminal/locked.ss" home)
    (remote-test:clean-up! home)))
