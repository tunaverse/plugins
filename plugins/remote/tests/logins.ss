#!tuna
(import (tuna) (test) (test-runner) (options) (jobs) (files) (buffers) (remote) (remote-test))

(remote-test:set-up!)

(define (path name) (string-append "/ssh:box:" remote-test:box "/" name))

(define (message-of thunk)
  (guard (c [(message-condition? c) (condition-message c)]) (thunk) 'none))

;; jobs reports what fails besides raising it.
(define (refusal thunk)
  (let ([message #f])
    (test-runner:reports-during (lambda () (set! message (message-of thunk))))
    message))

(test "C-g at the question logs in nowhere and saves no answer; a no is kept, and remote:connect asks again"
  (remote-test:answer!
    (lambda ()
      (let ([asking (current-task)])
        (spawn-task (lambda (restore) (cancel-task asking 'quit)))
        (suspend (lambda (resume) (void))))))
  (check-equal? "on ssh:box: canceled" (refusal (lambda () (files:visit (path "a.txt")))))
  (remote-test:answer! (lambda () #f))
  (check-equal? "on ssh:box: not connected: you chose not to log in there (M-x remote:connect asks again)"
    (refusal (lambda () (files:visit (path "a.txt")))))
  (check-equal? (make-list 2 "Log in to box, and put Tuna's remote server there? ") (remote-test:take-asked!))
  (check-equal? "on ssh:box: not connected: you chose not to log in there (M-x remote:connect asks again)"
    (refusal (lambda () (files:visit (path "a.txt")))))
  (check-equal? '(() 0) (list (remote-test:take-asked!) (remote-test:logins))))

(test "a program that is not the one named, a computer it cannot run on and a login refused are said, and not tried again by themselves"
  (remote-test:answer! (lambda () #t))
  (let ([right (remote:server-program)])
    (options:set! remote:server-program (cons (car right) (make-string 64 #\0)))
    (check-equal? (format "on ssh:box: not connected: ~a does not have the SHA-256 ~a (M-x remote:connect tries again)" (car right) (make-string 64 #\0))
      (refusal (lambda () (remote:connect "box"))))
    (options:set! remote:server-program right))
  (check-equal? 1 (length (remote-test:take-asked!)))
  (remote-test:ssh-first! "echo 'need Plan9 mips'; exec sleep 100")
  (check-equal? "on ssh:box: not connected: Tuna's remote server does not run on Plan9 mips (M-x remote:connect tries again)"
    (refusal (lambda () (remote:connect "box"))))
  (remote-test:ssh-first! "echo 'me@box: Permission denied (publickey).' >&2; exit 255")
  (let ([denied "on ssh:box: not connected: ssh says: me@box: Permission denied (publickey). (M-x remote:connect tries again)"])
    (check-equal? denied (refusal (lambda () (remote:connect "box"))))
    (let ([logins (remote-test:logins)])
      (check-equal? denied (refusal (lambda () (files:visit (path "a.txt")))))
      (check-equal? logins (remote-test:logins)))))

(test "a login whose ssh cannot be killed is given up all the same, and the next one is made"
  (define gone "on ssh:box: not connected: failed copying to there (M-x remote:connect tries again)")
  (remote-test:ssh-first! "echo 'failed copying to there'; exec sleep 100")
  (check-equal? gone (refusal (lambda () (remote-test:refusing-kills (lambda () (remote:connect "box"))))))
  (remote-test:ssh-first! "echo 'failed copying to there'; exit 1")
  (check-equal? gone (refusal (lambda () (remote:connect "box")))))

(test "a program damaged on its way is neither run nor kept there"
  (let ([broken (string-append (getenv "HOME") "/broken")] [hash (cdr (remote:server-program))] [cache (string-append remote-test:box "/.cache/tuna-remote-server")])
    (mkdir broken)
    (remote-test:write-text! (string-append broken "/head") "#!/bin/sh\n/usr/bin/head \"$@\" | tr s z\n")
    (chmod (string-append broken "/head") #o755)
    (remote-test:ssh-first! (string-append "PATH=" broken ":$PATH"))
    (check-equal? (format "on ssh:box: not connected: failed copying to ~a/~a (M-x remote:connect tries again)" cache hash)
      (refusal (lambda () (remote:connect "box"))))
    (check-equal? '() (remote-test:programs))
    (remote-test:ssh-first! ":")
    (remote:connect "box")
    (check-equal? (list hash) (remote-test:programs))))

(jobs:define-disk-worker (echo-there name input emit)
  (may-run-late)
  (emit input))

(test "what is asked of a computer while the question about logging in stands is done after the yes"
  (remote-test:take-asked!)
  (let ([answer #f] [answers '()])
    (define (ask-there! i)
      (jobs:start echo-there "/ssh:asked-meanwhile:/" i (lambda (v) (set! answers (append answers (list v)))) (lambda (ended) (void))))
    (remote-test:answer! (lambda () (suspend (lambda (resume) (set! answer resume)))))
    (ask-there! 1)
    (test-runner:wait-until (lambda () answer))
    (ask-there! 2)
    (ask-there! 3)
    (answer (lambda () #t))
    (test-runner:wait-until (lambda () (= 3 (length answers))) (lambda () answers))
    (check-equal? '(1 2 3) (list-sort < answers))
    (check-equal? 1 (length (remote-test:take-asked!)))))
