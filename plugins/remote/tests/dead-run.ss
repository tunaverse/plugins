#!tuna
(import (tuna) (test) (test-runner) (processes) (remote-test) (remote-test building))

(define (home name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "dead-run/init.ss")
    home))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? '(0 "") (list status errors))))

(define (dies file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 137 status)))

(define (servers-folder home) (string-append home "/.local/share/tuna/remote-servers"))

(test "a build on another computer outlives a SIGKILL of its Tuna"
  (let ([home (home "killed")])
    (dies "dead-run/building.ss" home)
    (passes "dead-run/built.ss" home)
    (remote-test:clean-up! home)))

(test "a build outlives a quit while the connection is down"
  (let ([home (home "cut")])
    (passes "dead-run/quitting-cut.ss" home)
    (passes "dead-run/built.ss" home)
    (remote-test:clean-up! home)))

(define (in-home home line) (test-runner:join (spawn-task (lambda (restore) (let-values ([(status out errors) (processes:run "sh" (list "-c" line "sh" home))]) (utf8->string out))))))

(test "a stop given while the connection is down outlives its Tuna"
  (let ([home (home "stopped")])
    (passes "dead-run/stopping-cut.ss" home)
    (check-equal? 0 (string-length (in-home home "for p in $(cat \"$1/pids\"); do kill -0 $p || echo gone; done")))
    (passes "dead-run/stopped.ss" home)
    (remote-test:clean-up! home)))

(test "a build whose Tuna hung and was killed between hearing of its end and showing it is shown whole by the next"
  (let ([home (home "frozen")])
    (dies "dead-run/frozen.ss" home)
    ;; Had the first noted that the build is to end, this one would end it
    ;; before runs could ask for it.
    (test-runner:make-home! home "dead-run/without-runs-init.ss")
    (passes "dead-run/without-runs.ss" home)
    (test-runner:make-home! home "dead-run/init.ss")
    (passes "dead-run/built.ss" home)
    (remote-test:clean-up! home)))

(test "a Tuna that quits as a build ends leaves nothing of it there once the next has started"
  (let ([home (home "ending")])
    ;; The runner says that its file ended by exit.
    (test-runner:run-file "dead-run/ending.ss" home)
    (passes "dead-run/after-ending.ss" home)
    (remote-test:clean-up! home)))

;; The system deletes what is old in /tmp, but for a socket something
;; listens on.
(test "a build comes back though all but the sockets there was deleted"
  (let ([home (home "aged")])
    (dies "dead-run/building.ss" home)
    (in-home home "find \"$(cat \"$1/sockets\")\" -type f -delete")
    (passes "dead-run/built.ss" home)
    (remote-test:clean-up! home)))

(when (file-exists? "/proc/sys/kernel/random/boot_id")
  (test "a build on a computer that was started again is told of as that"
    (let ([home (home "restarted")])
      (dies "dead-run/building.ss" home)
      ;; The kernel's id of its start, as Tuna saved it, is made another's.
      (in-home home "grep -rl $(cat /proc/sys/kernel/random/boot_id) \"$1/.local/share/tuna\" | xargs sed -i s/$(cat /proc/sys/kernel/random/boot_id)/another-start/")
      (remote-test:clean-up! home)
      (let-values ([(status errors) (test-runner:run-file "dead-run/restarted.ss" home)])
        (check-equal? '(0 "! (runs) processes: on ssh:box: it was restarted, or is another computer now, so the program is gone\n") (list status errors)))
      (remote-test:clean-up! home))))

(test "a save under way as its Tuna dies ends whole, and holds up no build"
  (let ([home (home "saving")])
    (dies "dead-run/saving.ss" home)
    (passes "dead-run/built-while-saved.ss" home)
    (remote-test:clean-up! home)))

(test "a server left stopped keeps the build until the user says to end it; one saved under another computer's name is left alone"
  (let* ([home (home "stuck")] [folder (servers-folder home)])
    (dies "dead-run/building.ss" home)
    (let ([id (car (directory-list folder))] [other "0123456789abcdef"])
      (remote-test:write-text! (string-append folder "/" other) "(\"another-computer\" \"box\")")
      (test-runner:join
        (spawn-task
          (lambda (restore)
            (let ([pid (remote-test:read-text (string-append home "/" id ".pid"))])
              (system (string-append "kill -STOP " pid))))))
      (passes "dead-run/stuck.ss" home)
      (check-equal? #t (and (member other (directory-list folder)) #t))
      (check-equal? #f (and (member id (directory-list folder)) #t))
      (remote-test:clean-up! home))))

(test "a build lost from sight says so, and is found and shown whole by the next Tuna"
  (let ([home (home "lost")])
    (passes "dead-run/lost.ss" home)
    (passes "dead-run/built.ss" home)
    (remote-test:clean-up! home)))

(test "a build lost from sight whose buffer was killed is not looked for again"
  (let ([home (home "lost-killed")])
    (passes "dead-run/lost-killed.ss" home)
    (passes "dead-run/not-asked.ss" home)
    (remote-test:clean-up! home)))

(test "a second Tuna of a data folder is refused the build of the first, which keeps it"
  (test-runner:make-home! (getenv "HOME") "dead-run/init.ss")
  (remote-test:set-up!)
  (remote-test:answer! (lambda () #t))
  (remote-test/building:start!)
  (test-runner:wait-until (lambda () (remote-test/building:holds? "line 2\n")))
  (let-values ([(status errors) (test-runner:run-file "dead-run/second.ss" (getenv "HOME"))])
    (check-equal? 0 status))
  (check-equal? 3 (remote-test/building:ended))
  (check-equal? remote-test/building:output (remote-test/building:shown)))

(remote-test:clean-up! (getenv "HOME"))
