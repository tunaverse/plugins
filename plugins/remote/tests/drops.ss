#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (jobs) (timers) (files) (buffers) (document) (remote) (remote-test))

(remote-test:set-up!)

(define (there name) (string-append remote-test:box "/" name))
(define (path name) (string-append "/ssh:box:" (there name)))

(define ended "on ssh:box: Tuna's remote server there ended while this ran")

(define (messages-during thunk) (map condition-message (test-runner:reports-during thunk)))

(jobs:define-disk-worker (name-of name input emit)
  (may-run-late)
  (emit name))

;; Called once as the main thread hears that the server ended, before
;; remote acts on it.
(define at-server-end #f)

;; What remote does with what its line hears.
(define tell-line #f)
(define last-job #f)

(define (hear-line start worker . arguments)
  (if (string=? "#<worker %line>" (format "~s" worker))
      (let-values ([(input on-result on-end) (apply values arguments)])
        (start worker input
          (lambda (v)
            (when (and at-server-end (pair? v) (eq? 'new-server (car v)))
              (let ([act at-server-end]) (set! at-server-end #f) (act)))
            (set! tell-line on-result)
            (when (and (pair? v) (eq? 'message (car v))) (set! last-job (vector-ref (cdr v) 1)))
            (on-result v))
          on-end))
      (apply start worker arguments)))

(advice-add! jobs:start hear-line)
(remote-test:answer! (lambda () #t))
(remote-test:write-text! (there "a.txt") "a\n")

(define b #f)

(define (saves? text)
  (buffers:replace! b 1 1 text)
  (files:save-buffer b)
  (and (not (buffers:modified? b)) (string=? (document:text (buffers:document b)) (remote-test:read-text (there "a.txt")))))

(test "a job started after the server ended, and before Tuna has dealt with that, is not ended with it"
  (set! b (files:visit (path "a.txt")))
  (let ([told '()])
    (set! at-server-end
      (lambda () (jobs:start name-of (path "later") #f (lambda (v) (set! told (cons v told))) (lambda (e) (set! told (cons e told))))))
    (check-equal? (list ended) (messages-during (lambda () (remote-test:kill-server!) (check (saves? "1 ")))))
    (test-runner:wait-until (lambda () (= 2 (length told))))
    (check-equal? (list #f (there "later")) told)))

(test "a connection that says nothing more is given up after a while, and a save lands through a new login"
  (let ([logins (remote-test:logins)])
    (remote-test:signal-line! "-STOP")
    (check-equal? '() (messages-during (lambda () (check (saves? "2 ")))))
    (check-equal? (+ logins 1) (remote-test:logins))))

(test "words of a login that came about, as after a mistyped password, are no refusal when its connection ends"
  (remote-test:ssh-first! "echo 'Permission denied, please try again.' >&2; echo 'cat: /etc/motd.d/x: Permission denied' >&2; echo 'x: Permission denied (publickey).' >&2")
  (messages-during (lambda () (remote-test:kill-server!) (check (saves? "3 "))))
  (check-equal? (list ended) (messages-during (lambda () (remote-test:kill-server!) (check (saves? "4 "))))))

(test "a login that asks the user waits for the answer, however long the logins before took"
  (remote-test:ssh-first! "\"$SSH_ASKPASS\" 'Password: ' > /dev/null || exit 255")
  (options:set! ask:password-reader
    (lambda (question)
      (suspend (lambda (resume) (timers:run-after 8 (lambda () (resume void)))))
      "secret"))
  (let ([logins (remote-test:logins)])
    (messages-during (lambda () (remote-test:kill-server!) (check (saves? "5 "))))
    (check-equal? (+ logins 1) (remote-test:logins)))
  (options:unset! ask:password-reader)
  (remote-test:ssh-first! ":"))

(test "after an answer that makes no sense the next use logs in anew, to a server that knows nothing of the old line"
  (remote-test:ssh-first! "echo ready; sleep 1; printf '\\377\\377\\377\\377'; exec sleep 100")
  (let ([message #f] [id (remote-test:last-id)])
    (messages-during
      (lambda ()
        (remote-test:kill-server!)
        (guard (c [#t (set! message (condition-message c))])
          (remote-test:refusing-kills (lambda () (files:visit (path "b.txt")))))))
    (check-equal? "on ssh:box: the connection to it failed" message)
    (remote-test:ssh-first! ":")
    (check-equal? (path "b.txt") (files:path (files:visit (path "b.txt"))))
    (check-equal? #f (string=? id (remote-test:last-id)))))

(jobs:define-disk-worker (waiting name input emit receive)
  (may-run-late)
  (emit 'waits)
  (receive))

(test "nonsense from one job ends that job and no other"
  (let* ([told (make-vector 2 '())]
         [js (map (lambda (i)
                    (jobs:start waiting (path "") #f (lambda (v) (vector-set! told i (cons v (vector-ref told i))))
                      (lambda (ended) (vector-set! told i (cons ended (vector-ref told i))))))
                  '(0 1))])
    (test-runner:wait-until (lambda () (for-all pair? (vector->list told))))
    (check-equal? '("on ssh:box: what it sent makes no sense")
      (messages-during
        (lambda ()
          ;; Its jobs are numbered from 1, and the second of these is the last.
          (tell-line (cons 'nonsense last-job))
          (test-runner:wait-until (lambda () (pair? (cdr (vector-ref told 1))))))))
    (check-equal? '(waits) (vector-ref told 0))
    (jobs:stop! (car js))
    (test-runner:wait-until (lambda () (pair? (cdr (vector-ref told 0)))))
    (check-equal? '(stopped waits) (vector-ref told 0))))

(test "a notice is shown when it is text, its first line alone"
  (define (warned v)
    (let* ([said '()] [keep (lambda (next c) (set! said (cons (apply format (condition-message c) (condition-irritants c)) said)))])
      (advice-add! report keep)
      (tell-line (cons 'message (vector 'notice 0 v)))
      (advice-remove! report keep)
      said))
  (check-equal? '("box: one") (warned "one\ntwo"))
  (check-equal? (+ 5 400) (string-length (car (warned (make-string 100000 #\x)))))
  (for-each (lambda (v) (check-equal? '() (warned v))) (list (expt 10 1000) '(a) 'word #f)))

(advice-remove! jobs:start hear-line)
