#!tuna
(import (tuna) (test) (test-runner) (options) (jobs) (files) (buffers) (document) (views) (layout) (processes) (remote) (remote-test))

(remote-test:set-up!)

(define (there name) (string-append remote-test:box "/" name))
(define (path name) (string-append "/ssh:box:" (there name)))
(define (text b) (document:text (buffers:document b)))

;; What the status line of the one view that shows B says of a computer.
(define (shown b)
  (let ([v (or (find (lambda (v) (eq? b (views:buffer v))) (layout:views)) (begin (layout:switch-to-buffer b) (layout:selected-view)))])
    (remote:show-computer v)))

(remote-test:answer! (lambda () #t))
(remote-test:write-text! (there "a name.txt") "one\n")

(define b #f)

(test "a file there opens through one login, which asks once and puts the program there under its hash"
  (set! b (files:visit (path "a name.txt")))
  (check-equal? (list (path "a name.txt") "one\n") (list (files:path b) (text b)))
  (check-equal? '("Log in to box, and put Tuna's remote server there? ") (remote-test:take-asked!))
  (check-equal? (list (cdr (remote:server-program))) (remote-test:programs))
  (files:visit (path "missing.txt"))
  (check-equal? '(() 1) (list (remote-test:take-asked!) (remote-test:logins))))

(test "~ is the home folder there"
  (check-equal? (path "a name.txt") (files:expanded-path "/ssh:box:~/a name.txt")))

(test "a file longer than one part is saved and read back whole"
  (let ([long (apply string-append (map (lambda (i) (format "line ~a é\n" i)) (iota 40000)))])
    (buffers:replace! b 1 1 long)
    (files:save-buffer b)
    (check-equal? #t (string=? (string-append long "one\n") (remote-test:read-text (there "a name.txt"))))
    (check-equal? #f (buffers:modified? b))
    (remote-test:write-text! (there "a name.txt") (string-append "changed\n" long))
    (files:revert-from-file b)
    (check-equal? #t (string=? (string-append "changed\n" long) (text b)))))

(test "a save under way when the server ends is made once more, and what is typed meanwhile stays"
  (remote-test:ssh-first! "sleep 1")
  (buffers:replace! b 1 1 "saved ")
  (let ([saved (text b)] [saving #f])
    (let ([reports (test-runner:reports-during
                     (lambda ()
                       (remote-test:kill-server!)
                       (set! saving (spawn-task (lambda (restore) (files:save-buffer b))))
                       (test-runner:wait-until (lambda () (equal? "box waiting" (shown b))))
                       (buffers:replace! b 1 1 "typed ")
                       (test-runner:join saving)))])
      (check-equal? '() (map condition-message reports)))
    (check-equal? #t (string=? saved (remote-test:read-text (there "a name.txt"))))
    (check-equal? (list #t #t "box") (list (string=? (string-append "typed " saved) (text b)) (buffers:modified? b) (shown b)))))

(test "a visit under way when the server ends logs in again and opens the file"
  (remote-test:kill-server!)
  (check-equal? (path "a third.txt") (files:path (files:visit (path "a third.txt")))))

(jobs:define-disk-worker (raising name input emit)
  (may-run-late)
  (car input))

(jobs:define-disk-worker (echo name input emit receive)
  (may-run-late)
  (emit (receive))
  (receive))

(test "what a body raises there comes back as an error that names the computer; it is sent values, and a stop ends it"
  (let ([message #f])
    (test-runner:reports-during (lambda () (guard (c [#t (set! message (condition-message c))]) (jobs:call raising (path "") 1))))
    (check-equal? "on ssh:box: Exception in car: 1 is not a pair" message))
  (let* ([told '()] [j (jobs:start echo (path "") #f (lambda (v) (set! told (cons v told))) (lambda (ended) (set! told (cons ended told))))])
    (jobs:send! j '(a "b" #\c 1/2 #vu8(1)))
    (test-runner:wait-until (lambda () (pair? told)))
    (jobs:stop! j)
    (test-runner:wait-until (lambda () (pair? (cdr told))))
    (check-equal? '(stopped (a "b" #\c 1/2 #vu8(1))) told)))

;; Named by the test, so that nothing the disk holds decides.
(jobs:define-disk-worker (noter name input emit)
  (call-with-output-file name (lambda (p) (put-string p input)) 'append)
  (emit 'noted))

(jobs:define-disk-worker (slow-noter name input emit)
  (call-with-output-file name (lambda (p) (put-string p input)) 'append)
  (sleep (make-time 'time-duration 0 30)))

(define (outcome-of thunk)
  (let ([message #f])
    (test-runner:reports-during (lambda () (guard (c [#t (set! message (list (condition-message c) (jobs:unanswered? c)))]) (thunk))))
    message))

(define (noted) (if (file-exists? (there "notes")) (remote-test:read-text (there "notes")) ""))

(test "a job that must not run late runs; asked while the computer is away, it says after 10 seconds that it was not done, and it never is"
  (check-equal? 'noted (jobs:call noter (path "notes") "a"))
  (remote-test:signal-line! "-KILL")
  (remote-test:ssh-first! "sleep 13")
  (check-equal? '("on ssh:box: not done: it did not answer within 10 seconds" #f) (outcome-of (lambda () (jobs:call noter (path "notes") "b"))))
  (remote-test:ssh-first! ":")
  (files:visit (path "a fourth.txt"))
  (check-equal? 'noted (jobs:call noter (path "notes") "c"))
  (check-equal? "ac" (noted)))

(define (wait-until-logged-out!)
  (test-runner:wait-until (lambda () (not (exists (lambda (p) (string=? "ssh" (car (processes:command-line p)))) (processes:all))))))

(test "a server that ends with a job leaves it not known, and one asked of the server that ended is done by the next"
  (let ([outcome (outcome-of
                   (lambda ()
                     (spawn-task (lambda (restore) (test-runner:wait-until (lambda () (string=? "acd" (noted)))) (remote-test:kill-server!)))
                     (jobs:call slow-noter (path "notes") "d")))])
    (check-equal? '("on ssh:box: Tuna's remote server there ended, and whether this was done is not known" #t) outcome))
  (remote-test:kill-server!)
  (wait-until-logged-out!)
  (check-equal? 'noted (jobs:call noter (path "notes") "e"))
  (check-equal? "acde" (noted)))

(test "a job that never reached the server that ended is not done when one before it is not known"
  (let ([f #f] [g #f])
    (test-runner:reports-during
      (lambda ()
        (define (told-to! set) (lambda (c) (set (condition-message c))))
        (jobs:start slow-noter (path "notes") "f" void (told-to! (lambda (m) (set! f m))))
        (test-runner:wait-until (lambda () (string=? "acdef" (noted))))
        (remote-test:ssh-first! "sleep 2")
        (remote-test:kill-server!)
        (wait-until-logged-out!)
        (jobs:start noter (path "notes") "g" void (told-to! (lambda (m) (set! g m))))
        (test-runner:wait-until (lambda () (and f g)))))
    (remote-test:ssh-first! ":")
    (check-equal? "on ssh:box: Tuna's remote server there ended, and whether this was done is not known" f)
    (check-equal? "on ssh:box: not done: Tuna's remote server there had ended" g)
    (files:visit (path "a fifth.txt"))
    (check-equal? "acdef" (noted))))

(jobs:define-disk-worker (server-killer name input emit)
  (may-run-late)
  (call-with-output-file name (lambda (p) (put-string p input)) 'append)
  ((foreign-procedure "kill" (int int) int) ((foreign-procedure "getpid" () int)) 9)
  (sleep (make-time 'time-duration 0 30)))

(test "a reading that ends each server it runs on is started again once"
  (check-equal? '("on ssh:box: Tuna's remote server there ended while this ran" #t) (outcome-of (lambda () (jobs:call server-killer (path "kills") "k"))))
  (files:visit (path "a sixth.txt"))
  (check-equal? "kk" (remote-test:read-text (there "kills"))))

(test "a reading that has said something is not started again when its server ends"
  (let* ([told '()] [tell (lambda (v) (set! told (cons (if (condition? v) (condition-message v) v) told)))])
    (let ([j (jobs:start echo (path "") #f tell tell)])
      (jobs:send! j 'said)
      (test-runner:wait-until (lambda () (pair? told)))
      (test-runner:reports-during
        (lambda ()
          (remote-test:kill-server!)
          (test-runner:wait-until (lambda () (pair? (cdr told)))))))
    (check-equal? '("on ssh:box: Tuna's remote server there ended while this ran" said) told)))
