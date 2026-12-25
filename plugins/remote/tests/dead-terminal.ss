#!tuna
(import (tuna) (test) (test-runner) (timers) (processes) (remote-test) (remote-test homes) (processes-test fake-holder) (processes-test holding))

(define (held-folder home) (format "~a/tuna-~a/held/" (remote-test/homes:kept home "sockets") ((foreign-procedure "getuid" () unsigned-32))))

(test "a shell on another computer outlives a SIGKILL of its Tuna, and the next one shows it"
  (let ([home (remote-test/homes:made "killed")])
    (remote-test/homes:dies "dead-terminal/working.ss" home)
    (remote-test/homes:passes "dead-terminal/back.ss" home)
    (remote-test:clean-up! home)))

(test "a shell that ends while no Tuna runs is shown by the next"
  (let ([home (remote-test/homes:made "ended")])
    (remote-test/homes:dies "dead-terminal/ending.ss" home)
    (timers:sleep 2)
    (remote-test/homes:passes "dead-terminal/ended.ss" home)
    (remote-test:clean-up! home)))

(test "an agent in a terminal on another computer is kept until that has answered"
  (let ([home (remote-test/homes:made "agent")])
    (remote-test/homes:dies "dead-terminal/agent.ss" home)
    (test-runner:make-home! home "dead-terminal/slow-init.ss")
    (remote-test/homes:passes "dead-terminal/agent-back.ss" home)
    (remote-test:clean-up! home)))

(test "a shell whose holder is an older Tuna's is told of at each start, and goes on"
  (let* ([home (remote-test/homes:made "older")])
    (remote-test/homes:dies "dead-terminal/working.ss" home)
    (let ([path (string-append (held-folder home) (remote-test/homes:id-of home))])
      (processes-test/holding:kill! (processes-test/holding:parent (string->number (remote-test/homes:kept home "shell-pid"))) 9)
      (timers:sleep 1)
      (when (file-exists? path) (delete-file path))
      (let ([fake (processes-test/fake-holder:start path)])
        (remote-test/homes:passes "dead-terminal/older.ss" home)
        (remote-test/homes:passes "dead-terminal/older.ss" home)
        (check-equal? #f (processes-test/fake-holder:stopped? fake))))
    (remote-test:clean-up! home)))

(when (file-exists? "/proc/sys/kernel/random/boot_id")
  (test "a shell on a computer that was started again is told of as that"
    (let ([home (remote-test/homes:made "restarted")])
      (remote-test/homes:dies "dead-terminal/working.ss" home)
      ;; The kernel's id of its start, as Tuna saved it, is made another's.
      (processes:run "sh"
        (list "-c" "grep -rl $(cat /proc/sys/kernel/random/boot_id) \"$1/.local/share/tuna\" | xargs sed -i s/$(cat /proc/sys/kernel/random/boot_id)/another-start/" "sh" home))
      (remote-test:clean-up! home)
      (remote-test/homes:passes "dead-terminal/restarted.ss" home)
      (remote-test:clean-up! home))))
