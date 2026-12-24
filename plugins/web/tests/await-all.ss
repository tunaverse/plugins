#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (options) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(options:set! web:answer-seconds 1)

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

;; Tasks posted in one batch run in no order a test may rely on.
(define (sorted notes)
  (list-sort (lambda (x y) (string<? (format "~s" x) (format "~s" y))) notes))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define note '(("type" . "note")))

(define (answer question . fields) (append (list (cons "type" "view") (cons "q" question)) fields))

(define (told item name) (let ([e (assoc name item)]) (and e (cdr e))))

(tables:set! web:input-handlers "note" (lambda (client item) (note! (list 'note (told item "n")))))

(tables:set! web:input-handlers "view" (lambda (client item) (note! (list 'view (told item "placed")))))

(tables:set! web:unclaimed-answers "view" (lambda (client item) (note! (list 'unclaimed (told item "q") (told item "cells")))))

(define asked #f)

(define (ask! questions) (set! asked questions))

(define count 3)

(tables:set! web:input-handlers "round"
  (lambda (client item)
    (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))]
              [(error? e) (note! (list 'failed (condition-who e) (condition-message e)))])
      (note! (list 'answered
                   (map (lambda (item) (and item (list (told item "q") (told item "cells"))))
                        (web:await-all client 'test-round count ask!)))))))

(tables:set! web:input-handlers "again"
  (lambda (client item)
    (guard (e [(assertion-violation? e) (note! (list 'raised (condition-who e) (condition-message e)))])
      (web:await-all client 'test-again 2 (lambda (questions) (void))))))

(define round '(("type" . "round")))

(define screens 0)

(define (draw!)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (car (web-test/http:next p)))

(define (confirm!) (web-test/http:confirm! p screens))

(define (show-failure!)
  (draw!)
  (confirm!))

(define (advance! seconds)
  (timers:advance! seconds)
  (test-runner:wait-for-batch))

(define (report! item)
  (web-test/http:send-report! p item)
  (test-runner:wait-for-batch))

(timers:hold-clock!)

(test "a round gives its questions the next numbers, resumes once every one is answered, whatever the order, and gives the answers in the questions' order; the input typed meanwhile waits"
  (web-test/http:send! p round)
  (web-test/http:send! p note)
  (test-runner:wait-for-batch)
  (check-equal? 3 (length asked))
  (check-equal? (list (+ (car asked) 1) (+ (car asked) 2)) (cdr asked))
  (report! (answer (caddr asked) '("cells" . 3)))
  (report! (answer (car asked) '("cells" . 1)))
  (check-equal? '() (taken!))
  (report! (answer (cadr asked) '("cells" . 2)))
  (check-equal? `((answered ((,(car asked) 1) (,(cadr asked) 2) (,(caddr asked) 3))) (note 2)) (taken!)))

(test "a second answer to a question of the round is counted, not taken, and given to its type's entry for answers no command took; the round goes on waiting for the rest"
  (let ([ignored (web:ignored-answers)])
    (web-test/http:send! p round)
    (test-runner:wait-for-batch)
    (report! (answer (car asked) '("cells" . 1)))
    (report! (answer (car asked) '("cells" . 9)))
    (check-equal? `((unclaimed ,(car asked) 9)) (taken!))
    (check-equal? (+ ignored 1) (web:ignored-answers))
    (report! (answer (cadr asked) '("cells" . 2)))
    (report! (answer (caddr asked) '("cells" . 3)))
    (check-equal? `((answered ((,(car asked) 1) (,(cadr asked) 2) (,(caddr asked) 3)))) (taken!))))

(test "a round with one question unanswered at the limit fails as one wait does, by name and with the count of inputs not run; the answers it held go to their type's entry, and an answer that comes late is counted and goes there too"
  (let ([ignored (web:ignored-answers)])
    (web-test/http:send! p round)
    (web-test/http:send! p note)
    (test-runner:wait-for-batch)
    (report! (answer (car asked) '("cells" . 1)))
    (report! (answer (caddr asked) '("cells" . 3)))
    (advance! 5)
    (check-equal? '() (taken!))
    (check-equal? 'screen (draw!))
    (advance! 1.1)
    (check-equal? (sorted `((failed test-round "its page did not answer in 1 s, so 1 input typed after it was not run")
                            (unclaimed ,(car asked) 1) (unclaimed ,(caddr asked) 3)))
                  (sorted (taken!)))
    (confirm!)
    (show-failure!)
    (report! (answer (cadr asked) '("cells" . 2)))
    (check-equal? `((unclaimed ,(cadr asked) 2)) (taken!))
    (check-equal? (+ ignored 1) (web:ignored-answers))))

(test "the asker may end a question its page cannot be asked: its place among the answers holds #f, the round resumes when the rest are answered, and a round with every question ended resumes with no answer from the page"
  (web-test/http:send! p round)
  (test-runner:wait-for-batch)
  (check (web:skip-question! c (cadr asked)))
  (check (not (web:skip-question! c (cadr asked))))
  (report! (answer (car asked) '("cells" . 1)))
  (check-equal? '() (taken!))
  (report! (answer (caddr asked) '("cells" . 3)))
  (check-equal? `((answered ((,(car asked) 1) #f (,(caddr asked) 3)))) (taken!))
  (web-test/http:send! p round)
  (test-runner:wait-for-batch)
  (for-each (lambda (q) (web:skip-question! c q)) asked)
  (test-runner:wait-for-batch)
  (check-equal? '((answered (#f #f #f))) (taken!))
  (check (not (web:skip-question! c (car asked)))))

(test "a round stopped by a quit while it holds an answer gives that answer to its type's entry"
  (web:set-quit-test! c (lambda (item) (equal? (told item "type") "quit")))
  (tables:set! web:input-handlers "quit" (lambda (client item) (note! 'quit)))
  (web-test/http:send! p round)
  (test-runner:wait-for-batch)
  (report! (answer (car asked) '("cells" . 1)))
  (web-test/http:send! p '(("type" . "quit")))
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (check-equal? (sorted `((cancelled quit) (unclaimed ,(car asked) 1) quit)) (sorted (taken!)))
  (web:set-quit-test! c #f))

(test "a second round asked while the client awaits one raises under web:await-all, and leaves the first"
  (web-test/http:send! p round)
  (test-runner:wait-for-batch)
  (let ([first asked])
    (web-test/http:send-report! p '(("type" . "again")))
    (test-runner:wait-for-batch)
    (check-equal? '((raised web:await-all "the client already awaits an answer")) (taken!))
    (for-each (lambda (q) (web:skip-question! c q)) first)
    (test-runner:wait-for-batch)
    (check-equal? '((answered (#f #f #f))) (taken!))))

(test "web:await-all takes a client, a name, a count from 1 to 1024 and a procedure, and web:skip-question! a client and a question's number"
  (check-raises (test-runner:raised-with 'web:await-all "not a client") (web:await-all 'c 'who 1 ask!))
  (check-raises (test-runner:raised-with 'web:await-all "not a name") (web:await-all c "who" 1 ask!))
  (check-raises (test-runner:raised-with 'web:await-all "not a count from 1 to 1024") (web:await-all c 'who 0 ask!))
  (check-raises (test-runner:raised-with 'web:await-all "not a count from 1 to 1024") (web:await-all c 'who 1025 ask!))
  (check-raises (test-runner:raised-with 'web:await-all "not a procedure") (web:await-all c 'who 1 'ask))
  (check-raises (test-runner:raised-with 'web:skip-question! "not a client") (web:skip-question! 'c 1))
  (check-raises (test-runner:raised-with 'web:skip-question! "not a question's number") (web:skip-question! c 0)))
