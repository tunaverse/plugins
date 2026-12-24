#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (options) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(options:set! web:answer-seconds 1)

(define log '())
(define (note! x) (set! log (cons x log)))
(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define asked #f)
(define (ask! q) (set! asked q))

(tables:set! web:input-handlers "note" (lambda (client item) (note! (list 'note (cdr (assoc "n" item))))))

(tables:set! web:input-handlers "quit" (lambda (client item) (note! 'quit-ran)))

(tables:set! web:input-handlers "refuse"
  (lambda (client item)
    (guard (e [(error? e) (note! (list 'failed (condition-message e)))])
      (web:await client 'refuser ask!)
      (web:refuse-answer client 'refuser "no fit"))))

(define stepping #f)

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (set! stepping (current-task))
    (guard (e [(cancelled? e) (note! 'cancelled) (raise e)]
              [(error? e) (note! (list 'failed (condition-message e)))])
      (web:await client 'step ask!)
      (note! 'answered))))

(define applied 0)

;; The post is admitted before this returns, on the main thread's own
;; time, so the test chooses what the main loop has queued when it
;; arrives: a post sent from another thread arrives whenever it does.
(define (post-now! kind type number after . q)
  (web-test/http:status
    (web-test/http:post-in-batch "/input" '(("content-type" . "application/json"))
      (format "{\"client\": ~s, \"applied\": ~a, ~s: {\"type\": ~s, ~s: ~a~a}, \"after\": ~a}"
        (web-test/http:id p) applied (if (eq? kind 'input) "event" "report") type (if (eq? kind 'input) "n" "r") number
        (if (null? q) "" (format ", \"q\": ~a" (car q))) after))))

(define screens 0)

(define (draw!)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p screens)) "Tuna")
  (car (web-test/http:next p)))

(define (confirm!)
  (set! applied screens)
  (web-test/http:confirm! p screens))

(define (failures thunk)
  (map (lambda (r) (list (condition-who r) (condition-message r))) (test-runner:reports-during thunk 1)))

(timers:hold-clock!)

(test "a key that arrives after the answer and before the command resumes is not run when the command refuses the answer, and is counted"
  (check-equal? 204 (post-now! 'input "refuse" 1 0))
  (test-runner:wait-for-batch)
  (check-equal? 204 (post-now! 'report "view" 1 1 asked))
  (check-equal? 204 (post-now! 'input "note" 2 1))
  (test-runner:wait-for-batch)
  (check-equal? '((failed "no fit, so 1 input typed after it was not run")) (taken!))
  (check-equal? 'screen (draw!))
  (confirm!)
  (check-equal? 204 (post-now! 'input "note" 3 1))
  (test-runner:wait-for-batch)
  (check-equal? '((note 3)) (taken!)))

;; Of two timers due together the one made later runs first, so what
;; this one posts is handed to the main loop while the limit's own task
;; is still queued ahead of it.
(test "a key that arrives as the limit is reached is not run after the command fails, and is counted"
  (check-equal? 204 (post-now! 'input "step" 4 1))
  (test-runner:wait-for-batch)
  (check-equal? 'screen (draw!))
  (timers:run-after 1 (lambda () (post-now! 'input "note" 5 1)))
  (timers:advance! 1.1)
  (test-runner:wait-for-batch)
  (check-equal? '((failed "its page did not answer in 1 s, so 1 input typed after it was not run")) (taken!))
  (confirm!)
  (check-equal? 'screen (draw!))
  (confirm!)
  (check-equal? 204 (post-now! 'input "note" 6 1))
  (test-runner:wait-for-batch)
  (check-equal? '((note 6)) (taken!)))

(test "a quit that arrives as the limit is reached ends the wait before the limit can: nothing fails and nothing is reported, the quit runs, and the page types on"
  (web:set-quit-test! c (lambda (event) (equal? "quit" (cdr (assoc "type" event)))))
  (check-equal? 204 (post-now! 'input "step" 7 1))
  (test-runner:wait-for-batch)
  (check-equal? 'screen (draw!))
  (timers:run-after 1 (lambda () (post-now! 'input "quit" 8 1)))
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (timers:advance! 1.1)
        (test-runner:wait-for-batch)
        (test-runner:wait-for-batch))))
  (check-equal? '(cancelled quit-ran) (taken!))
  (confirm!)
  (check-equal? 204 (post-now! 'input "note" 9 1))
  (test-runner:wait-for-batch)
  (check-equal? '((note 9)) (taken!))
  (web:set-quit-test! c #f))

(test "a cancel that is no quit, landing as the limit is reached, ends the command before it can raise: the failure is reported all the same, with the count, and the page types again once it has applied a screen sent since"
  (check-equal? 204 (post-now! 'input "step" 10 1))
  (test-runner:wait-for-batch)
  (check-equal? 204 (post-now! 'input "note" 11 1))
  (check-equal? 'screen (draw!))
  (timers:run-after 1 (lambda () (cancel-task stepping 'stopped)))
  (check-equal? '((step "its page did not answer in 1 s, so 1 input typed after it was not run"))
    (failures (lambda () (timers:advance! 1.1))))
  (check-equal? '(cancelled) (taken!))
  (confirm!)
  (check-equal? 'screen (draw!))
  (confirm!)
  (check-equal? 204 (post-now! 'input "note" 12 1))
  (test-runner:wait-for-batch)
  (check-equal? '((note 12)) (taken!)))

;; The handler meets no point where a cancel lands between its answer and
;; its end, so it ends answered.
(test "a quit that arrives once the answer has, before the command has run again, finds the wait over: nothing is discarded or reported, and the key held behind the command runs after it"
  (web:set-quit-test! c (lambda (event) (equal? "quit" (cdr (assoc "type" event)))))
  (check-equal? 204 (post-now! 'input "step" 13 1))
  (test-runner:wait-for-batch)
  (check-equal? 204 (post-now! 'input "note" 14 1))
  (check-equal? 204 (post-now! 'report "view" 2 14 asked))
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (check-equal? 204 (post-now! 'input "quit" 15 2))
        (test-runner:wait-for-batch)
        (test-runner:wait-for-batch))))
  (check-equal? '(answered (note 14) quit-ran) (taken!))
  (web:set-quit-test! c #f))

(timers:release-clock!)
