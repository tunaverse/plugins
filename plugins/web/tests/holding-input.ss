(import (tuna) (test) (test-runner) (web) (options) (tables))

(define notes '())
(define (note! x) (set! notes (cons x notes)))
(define (taken!) (let ([l (reverse notes)]) (set! notes '()) l))
(define (wait-for-notes n) (test-runner:wait-until (lambda () (>= (length notes) n))))

(define client (web:open-client void void))
(web:set-quit-test! client (lambda (item) (equal? '("type" . "quit") (car item))))

(define (post! type) (web:post-input! client (list (cons "type" type))))

(define (handle! type procedure)
  (tables:set! web:input-handlers type
    (lambda (client item) (guard (c [(not (warning-only? c)) (note! (if (cancelled? c) 'cancelled (condition-message c))) (raise c)]) (procedure)))))

(define resume #f)
(define (answer) (suspend (lambda (r) (set! resume r))))

(for-each (lambda (type) (handle! type (lambda () (note! type)))) '("a" "b" "quit"))
(handle! "ask" (lambda () (note! (web:holding-input 'ask answer))))

(test "what arrives while a command waits runs after it, in order"
  (post! "ask")
  (test-runner:wait-for-batch)
  (check-equal? #t (web:command-waits? client))
  (post! "a")
  (post! "b")
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (resume (lambda () 'answer))
  (wait-for-notes 3)
  (check-equal? '(answer "a" "b") (taken!))
  (check-equal? #f (web:command-waits? client)))

(test "it returns every value of its procedure, and passes on what that raises and warns"
  (handle! "values" (lambda () (call-with-values (lambda () (web:holding-input 'ask (lambda () (answer) (values 1 2)))) (lambda l (note! l)))))
  (handle! "raise" (lambda () (web:holding-input 'ask (lambda () (error 'ask "broken")))))
  (handle! "warn" (lambda () (note! (web:holding-input 'ask (lambda () (warning 'ask "odd") 'after)))))
  (post! "values")
  (test-runner:wait-for-batch)
  (resume void)
  (wait-for-notes 1)
  (check-equal? '((1 2)) (taken!))
  (check-equal? '("broken" "odd")
    (map condition-message
      (test-runner:reports-during (lambda () (post! "raise") (post! "warn") (post! "a") (wait-for-notes 3)))))
  (check-equal? '("broken" after "a") (taken!)))

(test "a warning on the way lets nothing through"
  (handle! "warn-and-wait" (lambda () (note! (web:holding-input 'ask (lambda () (warning 'ask "odd") (answer))))))
  (test-runner:reports-during (lambda () (post! "warn-and-wait") (test-runner:wait-for-batch)))
  (post! "a")
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (check-equal? '(#t ()) (list (web:command-waits? client) (taken!)))
  (resume (lambda () 'answer))
  (wait-for-notes 2)
  (check-equal? '(answer "a") (taken!)))

(test "a command given no answer in web:answer-seconds fails and says so, and what came meanwhile does not run"
  (options:set! web:answer-seconds .2)
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (post! "ask")
                     (post! "a")
                     (post! "b")
                     (wait-for-notes 1)))])
    (check-equal? '((ask "no answer in 0.2 s, so 2 inputs typed after it were not run"))
                  (map (lambda (c) (list (condition-who c) (condition-message c))) reports)))
  (post! "b")
  (wait-for-notes 2)
  (check-equal? '("no answer in 0.2 s, so 2 inputs typed after it were not run" "b") (taken!))
  (resume (lambda () 'late))
  (options:unset! web:answer-seconds))

(test "a wait inside a wait holds until both have ended, and the inner limit is the one that ends it"
  (handle! "nested" (lambda ()
                      (note! (web:holding-input 'outer
                               (lambda ()
                                 (let ([first (web:holding-input 'inner answer)])
                                   (list first (answer))))))))
  (post! "nested")
  (post! "a")
  (test-runner:wait-for-batch)
  (resume (lambda () 1))
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (check-equal? '() (taken!))
  (resume (lambda () 2))
  (wait-for-notes 2)
  (check-equal? '((1 2) "a") (taken!)))

;; The answer is queued before the main thread, kept busy here, comes to
;; the limit, so the limit's cancel finds a task with its answer.
(test "a limit that passes as the answer comes ends the wait, not the command later"
  (options:set! web:answer-seconds .1)
  (test-runner:reports-during
    (lambda ()
      (post! "ask")
      (post! "a")
      (test-runner:wait-for-batch)
      (let ([until (add-duration (current-time 'time-monotonic) (make-time 'time-duration 0 1))])
        (let loop () (when (time<? (current-time 'time-monotonic) until) (loop))))
      (resume (lambda () 'answer))
      (wait-for-notes 1)))
  (post! "b")
  (test-runner:wait-until (lambda () (member "b" notes)))
  (check-equal? '("no answer in 0.1 s, so 1 input typed after it was not run" "b") (taken!))
  (options:unset! web:answer-seconds))

(test "a quit ends the wait and drops what was typed before it, saying how many; the quit and what comes after run"
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (post! "ask")
                     (test-runner:wait-for-batch)
                     (post! "a")
                     (post! "b")
                     (post! "quit")
                     (post! "b")
                     (wait-for-notes 3)))])
    (check-equal? '((ask "a quit ended it, so 2 inputs typed after it were not run"))
                  (map (lambda (c) (list (condition-who c) (condition-message c))) reports)))
  (check-equal? '(cancelled "quit" "b") (taken!)))

(test "a quit that ends a question to the page asked inside a wait counts what it drops once"
  (handle! "ask-page" (lambda () (web:holding-input 'outer (lambda () (web:await client 'inner (lambda (question) (void)))))))
  (check-equal? '((inner "a quit ended it, so 2 inputs typed after it were not run"))
    (map (lambda (c) (list (condition-who c) (condition-message c)))
      (test-runner:reports-during
        (lambda ()
          (post! "ask-page")
          (test-runner:wait-for-batch)
          (post! "a")
          (post! "b")
          (post! "quit")
          (wait-for-notes 2)
          (test-runner:wait-for-batch)))))
  (check-equal? '(cancelled "quit") (taken!)))

(test "with no client it only calls its procedure, without a limit; it checks its arguments and that it is in a task"
  (options:set! web:answer-seconds .05)
  (spawn-task (lambda (restore) (note! (web:holding-input 'ask answer))))
  (test-runner:wait-for-batch)
  (join-task (fork-task (lambda (restore) (sleep (make-time 'time-duration 150000000 0)))))
  (resume (lambda () 'plain))
  (wait-for-notes 1)
  (check-equal? '(plain) (taken!))
  (options:unset! web:answer-seconds)
  (let ([raised-by (lambda (who) (lambda (c) (and (who-condition? c) (eq? who (condition-who c)))))])
    (check-raises (raised-by 'web:holding-input) (web:holding-input "ask" void))
    (check-raises (raised-by 'web:holding-input) (web:holding-input 'ask 'procedure))
    (check-raises (raised-by 'web:command-waits?) (web:command-waits? 'client))))

(test "a question to the page holds input too, but does not count as a command's own wait"
  (let ([question #f])
    (handle! "page" (lambda () (note! (cdr (assoc "text" (web:await client 'ask (lambda (q) (set! question q))))))))
    (post! "page")
    (test-runner:wait-for-batch)
    (post! "a")
    (test-runner:wait-for-batch)
    (check-equal? '(#f ()) (list (web:command-waits? client) (taken!)))
    (web:post-report! client (list (cons "type" "answer") (cons "q" question) (cons "text" "told")))
    (wait-for-notes 2)
    (check-equal? '("told" "a") (taken!))))
