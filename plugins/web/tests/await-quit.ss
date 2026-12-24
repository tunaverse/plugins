#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (tables) (web-test http)
        (rename (only (chezscheme) sleep) (sleep chez:sleep)))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define log '())
(define (note! x) (set! log (cons x log)))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define (told item name) (let ([e (assoc name item)]) (and e (cdr e))))

(define (answer question cells) (list (cons "type" "view") (cons "q" question) (cons "cells" cells)))

(tables:set! web:unclaimed-answers "view" (lambda (client item) (note! (list 'unclaimed (told item "q") (told item "cells")))))

(tables:set! web:input-handlers "quit" (lambda (client item) (note! 'quit)))

(define asked #f)

(tables:set! web:input-handlers "round"
  (lambda (client item)
    (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))])
      (note! (list 'answered (length (web:await-all client 'test-round 2 (lambda (questions) (set! asked questions)))))))))

(web:set-quit-test! c (lambda (item) (equal? (told item "type") "quit")))

;; The quit and the last answer go in one form's posts, so the command
;; the quit cancelled has not run again when the answer resumes it: it
;; ends cancelled, given no answer.
(test "a round whose last answer comes after a quit cancelled it and before it has run again gives every answer to its type's entry"
  (check-equal? '(204) (web-test/http:send-posts! p (list (list 'input 1 0 '(("type" . "round"))))))
  (test-runner:wait-for-batch)
  (check-equal? '(204) (web-test/http:send-posts! p (list (list 'report 1 1 (answer (car asked) 1)))))
  (test-runner:wait-for-batch)
  (check-equal? '() log)
  (check-equal? '(204 204)
    (web-test/http:send-posts! p (list (list 'input 2 1 '(("type" . "quit"))) (list 'report 2 2 (answer (cadr asked) 2)))))
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch)
  (check-equal? `((cancelled quit) (unclaimed ,(car asked) 1) (unclaimed ,(cadr asked) 2) quit)
                (list-sort (lambda (x y) (string<? (format "~s" x) (format "~s" y))) log)))

(tables:set! web:input-handlers "note" (lambda (client item) (note! (list 'note (told item "n")))))

(tables:set! web:input-handlers "step"
  (lambda (client item)
    (guard (e [(cancelled? e) (note! (list 'cancelled (cancelled-reason e)))])
      (note! (list 'answered (web:await client 'test-step (lambda (question) (set! asked question))))))))

(define (taken!) (let ([l (reverse log)]) (set! log '()) l))

(define (shown reports) (map (lambda (r) (list (condition-who r) (condition-message r))) reports))

(define (step! n)
  (taken!)
  (check-equal? '(204) (web-test/http:send-posts! p (list (list 'input n 2 '(("type" . "step"))))))
  (test-runner:wait-for-batch))

(define (settle!)
  (test-runner:wait-for-batch)
  (test-runner:wait-for-batch))

(test "a quit discards the inputs that arrived before it and tells how many; the quit and the input sent after it run"
  (step! 3)
  (check-equal? '((test-step "a quit ended it, so 2 inputs typed after it were not run"))
    (shown
      (test-runner:reports-during
        (lambda ()
          (web-test/http:send-posts! p
            (list (list 'input 4 2 '(("type" . "note"))) (list 'input 5 2 '(("type" . "note")))
                  (list 'input 6 2 '(("type" . "quit"))) (list 'input 7 2 '(("type" . "note"))))))
        1)))
  (settle!)
  (check-equal? '((cancelled quit) quit (note 7)) (taken!)))

(test "an input sent after the quit whose post arrives first runs once, with no report"
  (step! 8)
  (check-equal? '()
    (shown
      (test-runner:reports-during
        (lambda ()
          (web-test/http:send-posts! p
            (list (list 'input 10 2 '(("type" . "note"))) (list 'input 9 2 '(("type" . "quit")))))
          (settle!)))))
  (check-equal? '((cancelled quit) quit (note 10)) (taken!)))

(test "an input sent before the quit that arrives after it is not run and is counted late, with no report"
  (step! 11)
  (let ([late (web:late-events)])
    (check-equal? '()
      (shown
        (test-runner:reports-during
          (lambda ()
            (web-test/http:send-posts! p
              (list (list 'input 13 2 '(("type" . "quit"))) (list 'input 12 2 '(("type" . "note")))))
            (settle!)))))
    (check-equal? '((cancelled quit) quit) (taken!))
    (check-equal? (+ late 1) (web:late-events))))

(test "a quit with nothing held behind the wait reports nothing, and a second quit in a row discards nothing"
  (step! 14)
  (check-equal? '()
    (shown
      (test-runner:reports-during
        (lambda ()
          (web-test/http:send-posts! p (list (list 'input 15 2 '(("type" . "quit"))) (list 'input 16 2 '(("type" . "quit")))))
          (settle!)))))
  ;; The second may come while the first runs, which it then cancels.
  (check (member (filter (lambda (x) (eq? x 'quit)) (taken!)) '((quit) (quit quit))))
  (check-equal? '(204) (web-test/http:send-posts! p (list (list 'input 17 2 '(("type" . "note"))))))
  (settle!)
  (check-equal? '((note 17)) (taken!)))

;; The quit test runs under web's lock, which a note's task needs before
;; it can go behind the waiting command.
(test "a quit that arrives as an input typed ahead is put behind the wait ends the command, not that input"
  (step! 18)
  (let ([testing? #f] [sent #f])
    (web:set-quit-test! c
      (lambda (item)
        (and (equal? (told item "type") "quit")
             (begin
               (set! testing? #t)
               (chez:sleep (make-time 'time-duration 200000000 0))
               #t))))
    (check-equal? '((test-step "a quit ended it, so 1 input typed after it was not run"))
      (shown
        (test-runner:reports-during
          (lambda ()
            (fork-task
              (lambda (restore)
                (set! sent (web-test/http:send-posts! p
                             (list (list 'input 19 2 '(("type" . "note"))) (list 'input 20 2 '(("type" . "quit"))))))))
            (let loop () (unless testing? (chez:sleep (make-time 'time-duration 1000000 0)) (loop)))
            (test-runner:wait-until (lambda () sent)))
          1)))
    (settle!)
    (check-equal? '((cancelled quit) quit) (taken!))))

;; Posted in the main thread's own time, the command has not started when
;; the inputs after it arrive, so a quit among them finds nothing to
;; cancel and is queued behind it.
(define (step-with-queued! n . types)
  (taken!)
  (for-each
    (lambda (type k)
      (check-equal? 204
        (web-test/http:status
          (web-test/http:post-in-batch "/input" '(("content-type" . "application/json"))
            (format "{\"client\": ~s, \"applied\": 0, \"event\": {\"type\": ~s, \"n\": ~a}, \"after\": 2}" (web-test/http:id p) type (+ n k))))))
    (cons "step" types) (iota (+ 1 (length types))))
  (test-runner:wait-for-batch))

(define (quit-reports! n)
  (shown
    (test-runner:reports-during
      (lambda ()
        (web-test/http:send-posts! p (list (list 'input n 2 '(("type" . "quit")))))
        (settle!)))))

(test "a quit does not count or report an earlier one still queued behind the command, but does an input typed between them; none of them runs"
  (step-with-queued! 21 "quit")
  (check-equal? '() (quit-reports! 23))
  (check-equal? '((cancelled quit) quit) (taken!))
  (step-with-queued! 24 "quit" "note")
  (check-equal? '((test-step "a quit ended it, so 1 input typed after it was not run")) (quit-reports! 27))
  (check-equal? '((cancelled quit) quit) (taken!))
  (web:send-screen! c (haml (:p "after")) "Tuna")
  (let ([told (begin (web-test/http:next p 1) (web-test/http:outcomes p))])
    (check-equal? 27 (car told))
    (check-equal? '((22 22 discarded) (25 26 discarded)) (filter (lambda (run) (>= (car run) 22)) (cadr told)))))
