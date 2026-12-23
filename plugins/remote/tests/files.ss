(import (tuna) (test) (test-runner) (options) (jobs) (files) (buffers) (document) (views) (layout) (remote) (remote-test))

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
  (check-equal? (list (cdr (remote:server-program))) (directory-list (there ".cache/tuna-remote-server")))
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
      (check-equal? '("on ssh:box: Tuna's remote server there ended while this ran") (map condition-message reports)))
    (check-equal? #t (string=? saved (remote-test:read-text (there "a name.txt"))))
    (check-equal? (list #t #t "box") (list (string=? (string-append "typed " saved) (text b)) (buffers:modified? b) (shown b)))))

(test "a visit under way when the server ends says so, and the next one logs in again"
  (let ([raised #f])
    (test-runner:reports-during
      (lambda ()
        (remote-test:kill-server!)
        (guard (c [#t (set! raised (condition-message c))]) (files:visit (path "a third.txt")))))
    (check-equal? "on ssh:box: Tuna's remote server there ended while this ran" raised))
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

(test "a job that must not run late is refused"
  (let ([message #f])
    (test-runner:reports-during
      (lambda () (guard (c [#t (set! message (condition-message c))]) (files:make-folder (path "folder")))))
    (check-equal? "on ssh:box: Tuna can open and save files on another computer, and does nothing yet there that must not run late"
      message)))
