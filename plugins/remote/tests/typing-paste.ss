#!tuna
(import (tuna) (test) (options) (ask) (test-runner) (test-user) (timers) (web) (tables) (files) (buffers) (processes) (terminal) (terminal-test) (processes-test holding)
        (remote-test) (remote-test typing))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(test "a paste that a cut stops in the middle arrives not at all"
  (remote-test/typing:keeper! "pasted")
  (let ([logins (remote-test:logins)])
    (remote-test:carry-first! 1000000)
    (remote-test:signal-line! "-KILL")
    ;; Something is asked, or Tuna would not log in again.
    (files:kind remote-test/typing:folder)
    (check-equal? (+ 1 logins) (remote-test:logins))
    (remote-test:ssh-first! "sleep 12")
    (remote-test/typing:paste! (make-string 3000000 #\p))
    (remote-test/typing:wait-until-shown "1 paste ")
    (check (< logins (remote-test:logins)))
    (remote-test/typing:mend!)
    (timers:sleep 1)
    (check-equal? 0 (string-length (remote-test/typing:reached "pasted")))))

(test "a terminal closed in a cut asks without waiting for the computer, and ends its program once the computer is reached"
  (let ([t (remote-test/typing:start (list "sh" "-c" (format "echo $$ > '~a'; echo ready; exec sleep 600" (remote-test/typing:there "pid"))))])
    (terminal-test:show! t)
    (terminal-test:wait-for t "ready")
    (let ([pid (call-with-input-file (remote-test/typing:there "pid") read)])
      (remote-test/typing:cut! 8)
      (let ([asked '()])
        (options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) #t))
        (buffers:kill! t)
        (check-equal? (list #f '("box does not answer; kill *sh*<2> and what it runs? ")) (list (buffers:live? t) asked)))
      (check (processes-test/holding:running? pid))
      (test-runner:wait-until (lambda () (not (processes-test/holding:running? pid))))
      (remote-test:ssh-first! ":"))))

(remote-test:clean-up! (getenv "HOME"))
