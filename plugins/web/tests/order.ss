#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (options) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(options:set! web:answer-seconds 5)

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define (key text) (list (cons "type" "key") (cons "text" text)))

(define (told text) (list (cons "type" "told") (cons "text" text)))

(tables:set! web:input-handlers "key" (lambda (client item) (note! (cdr (assoc "text" item)))))

(tables:set! web:input-handlers "told" (lambda (client item) (note! (cdr (assoc "text" item)))))

(define asked #f)

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (guard (e [(error? e) (note! (list 'failed (condition-message e)))])
      (web:await client 'step (lambda (question) (set! asked question)))
      (note! 'answered))))

(define (send! page . posts) (web-test/http:send-posts! page posts))

(define (messages reports) (map condition-message reports))

;; What a timer posts runs in a batch after the one the time moved in.
(define (advance! seconds)
  (timers:advance! seconds)
  (test-runner:wait-for-batch))

(define (next-screen page)
  (let ([e (web-test/http:next page)])
    (if (and (pair? e) (eq? (car e) 'screen)) e (next-screen page))))

(define (page)
  (let ([p (web-test/http:page)])
    (web-test/http:connect! p)
    p))

(timers:hold-clock!)

(test "a report runs after the inputs its page gave out before it and an input after the reports before it, whichever post arrives first, and reports run in the order numbered"
  (let ([p (page)])
    (send! p (list 'report 1 1 (told "rest")))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (send! p (list 'input 1 0 (key "a")))
    (check-equal? '("a" "rest") (taken!))
    (send! p (list 'input 2 3 (key "b")) (list 'report 3 1 (told "second")))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (send! p (list 'report 2 1 (told "first")))
    (check-equal? '("first" "second" "b") (taken!))))

(test "a report that never arrives is passed over a tenth of a second after a post showed it was made, the input behind it then runs and no input is reported lost; the report is dropped and counted if it comes late, and a copy of one that ran is dropped"
  (let ([p (page)] [late (web:late-events)])
    (send! p (list 'input 1 1 (key "x")))
    (advance! 0.09)
    (check-equal? '() (taken!))
    (check-equal? '() (messages (test-runner:reports-during (lambda () (advance! 0.02)))))
    (check-equal? '("x") (taken!))
    (send! p (list 'report 1 0 (told "late")) (list 'report 2 1 (told "next")) (list 'report 2 1 (told "next")))
    (test-runner:wait-for-batch)
    (check-equal? '("next") (taken!))
    (check-equal? (+ late 2) (web:late-events))))

(test "an input that never arrives is reported lost a second after a report showed it was typed, and the report then runs"
  (let ([p (page)])
    (send! p (list 'input 1 0 (key "a")) (list 'report 1 2 (told "wheel")))
    (check-equal? '("a") (taken!))
    (advance! 0.99)
    (check-equal? '() (taken!))
    (check-equal? '("an input from this page never arrived")
      (messages (test-runner:reports-during (lambda () (advance! 0.02)) 1)))
    (check-equal? '("wheel") (taken!))
    (send! p (list 'report 2 2 (told "again")))
    (test-runner:wait-for-batch)
    (check-equal? '("again") (taken!))))

(test "an answer resumes its command though an input typed before it never arrived, which is reported lost a second later"
  (let ([p (page)])
    (send! p (list 'input 1 0 '(("type" . "step"))))
    (test-runner:wait-for-batch)
    (send! p (list 'report 1 2 (list (cons "type" "told") (cons "q" asked))))
    (test-runner:wait-for-batch)
    (check-equal? '(answered) (taken!))
    (check-equal? '("an input from this page never arrived")
      (messages (test-runner:reports-during (lambda () (advance! 1.01)) 1)))
    (check-equal? '() (taken!))))

(test "inputs deferred behind a waiting command were typed before an input that is lost, so they stay, and run when the command is answered"
  (let ([p (page)])
    (send! p (list 'input 1 0 '(("type" . "step"))) (list 'input 2 0 (key "before")) (list 'input 4 0 (key "after")))
    (test-runner:wait-for-batch)
    (check-equal? '("an input from this page never arrived, so 1 input typed after it was not run")
      (messages (test-runner:reports-during (lambda () (advance! 1.01)) 1)))
    (check-equal? '() (taken!))
    (send! p (list 'report 1 4 (list (cons "type" "told") (cons "q" asked))))
    (test-runner:wait-for-batch)
    (check-equal? '(answered "before") (taken!))))

(test "after an input is lost, what the page typed before it applied a screen sent since is not run, the first input typed after it says how many were not, and the screen goes though it shows nothing new"
  (let* ([p (page)] [c (car (reverse (web:clients)))])
    (web:send-screen! c (haml (:p "same")) "Tuna")
    (web-test/http:confirm! p (cadr (next-screen p)))
    (send! p (list 'input 2 0 (key "b")))
    (check-equal? '("an input from this page never arrived, so 1 input typed after it was not run")
      (messages (test-runner:reports-during (lambda () (advance! 1.01)) 1)))
    (send! p (list 'input 3 0 (key "c")) (list 'input 4 0 (key "d")))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))
    (web:send-screen! c (haml (:p "same")) "Tuna")
    (web-test/http:confirm! p (cadr (next-screen p)))
    (check-equal? '("~a more ~a typed before that showed ~a not run")
      (messages (test-runner:reports-during (lambda () (send! p (list 'input 5 0 (key "e")))) 1)))
    (check-equal? '("e") (taken!))))

(test "a report and an input that each claim to come after the other cannot be a page's: the report is dropped after a tenth of a second and the input runs"
  (let ([p (page)] [late (web:late-events)])
    (send! p (list 'input 1 1 (key "x")) (list 'report 1 1 (told "never")))
    (advance! 0.09)
    (check-equal? '() (taken!))
    (advance! 0.02)
    (check-equal? '("x") (taken!))
    (check-equal? (+ late 1) (web:late-events))))

(timers:release-clock!)
