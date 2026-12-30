#!tuna
(import (tuna) (test) (test-runner) (options) (timers) (jobs) (processes) (runs) (buffers) (files) (remote) (remote-test) (processes-test recorder) (processes-test family))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(define folder (string-append "/ssh:box:" remote-test:box "/"))
(define (there name) (string-append remote-test:box "/" name))

(define (outcome thunk)
  (let ([message #f])
    (test-runner:reports-during (lambda () (guard (c [#t (set! message (condition-message c))]) (thunk))))
    message))

(define (gone? pids) (not (exists processes-test/family:running? pids)))

(define (now) (let ([t (current-time 'time-monotonic)]) (+ (time-second t) (/ (time-nanosecond t) 1e9))))

(test "a program runs there with what the shell there gives, for as long as the command waits"
  (let-values ([(status out errors) (processes:run "sh" '("-c" "echo $HOME; cat") "typed" (processes:options [directory folder]))])
    (check-equal? (list 0 (string-append remote-test:box "\ntyped")) (list status (utf8->string out)))))

(test "a server killed as a command runs: whether it was done is not known, and its programs are gone within 2 seconds"
  (let* ([pids-file (there "pids")] [said #f]
         [task (spawn-task
                 (lambda (restore)
                   (set! said (outcome (lambda () (processes:run "sh" (processes-test/family:staying pids-file) #f (processes:options [directory folder])))))))]
         [pids (processes-test/family:wait-for-pids pids-file)] [killed (now)])
    (remote-test:kill-server!)
    (test-runner:wait-until (lambda () (gone? pids)))
    (check (< (- (now) killed) 2))
    (test-runner:join task)
    (check-equal? "on ssh:box: Tuna's remote server there ended, and whether this was done is not known" said)))

;; Kills the server SECONDS after a build is asked for. Returns how the
;; build was told to end and whether it ran.
(define (killed-at-start seconds)
  (let ([r (processes-test/recorder:make)] [mark (there (format "mark-~a" seconds))])
    (test-runner:reports-during
      (lambda ()
        (processes:start "sh" (list "-c" (format "echo ran >> '~a'; echo out; sleep .3; echo put; exit 4" mark))
          (processes-test/recorder:on-output r) (processes-test/recorder:on-exit r) (processes:options [directory folder] [held (processes:held-mode drop)]))
        (timers:sleep seconds)
        (remote-test:kill-server!)
        (processes-test/recorder:wait-for-exit r)))
    (let ([status (cadar (reverse (processes-test/recorder:events r)))])
      (list
        (if (condition? status) (condition-message status) (cons status (cadar (processes-test/recorder:events r))))
        (and (file-exists? mark) (remote-test:read-text mark))))))

(test "a server killed as a build starts: Tuna finds the build and shows all of it, or takes its start back and says so"
  (for-each
    (lambda (seconds)
      (let ([told (killed-at-start seconds)])
        (check-equal? told
          (find (lambda (right) (equal? told right))
            '(((4 . "out\nput\n") "ran\n")
              ("on ssh:box: not done: the program never started" #f)
              ("on ssh:box: not done: Tuna's remote server there had ended" #f))))))
    '(0 .03 .07 .12 .2)))

(define (wait-until-logged-out!)
  (test-runner:wait-until (lambda () (not (exists (lambda (p) (string=? "ssh" (car (processes:command-line p)))) (processes:all))))))

(define (started-while-away! name)
  (runs:start "*away*" (format "echo ran >> '~a'" (there name)) (processes:options [directory folder])))

(test "a build asked for after the server ended runs once on the next, and one stopped before that never does"
  (define (without-server act)
    (test-runner:wait-until (lambda () (not (exists processes:held? (processes:all)))))
    (remote-test:ssh-first! "sleep 2")
    (remote-test:kill-server!)
    (wait-until-logged-out!)
    (let* ([logins (remote-test:logins)] [result (act)])
      (test-runner:wait-until (lambda () (> (remote-test:logins) logins)))
      (remote-test:ssh-first! ":")
      result))
  (let ([b (without-server (lambda () (started-while-away! "kept")))])
    (test-runner:wait-until (lambda () (runs:status b)))
    (check-equal? '(0 "ran\n") (list (runs:status b) (remote-test:read-text (there "kept")))))
  (test-runner:reports-during
    (lambda ()
      (without-server (lambda () (runs:stop (started-while-away! "dropped"))))
      (files:visit (string-append folder "/after the stop.txt"))
      (timers:sleep 2)))
  (check-equal? #f (file-exists? (there "dropped"))))

(test "a stop given while the connection is down is kept, and ends the build once the computer is reached"
  (let* ([pids-file (there "stopped")]
         [b (runs:start "*stopped*" (cadr (processes-test/family:staying pids-file)) (processes:options [directory folder]))]
         [pids (processes-test/family:wait-for-pids pids-file)])
    (remote-test:ssh-first! "sleep 8")
    (remote-test:signal-line! "-STOP")
    (runs:stop b)
    (check-equal? 'stopped (runs:status b))
    (timers:sleep 1)
    (check-equal? #f (gone? pids))
    (test-runner:wait-until (lambda () (gone? pids)))
    (remote-test:ssh-first! ":")
    (test-runner:wait-until (lambda () (not (exists processes:held? (processes:all)))))))

(remote-test:clean-up! (getenv "HOME"))
