(import (tuna) (test) (test-runner) (web) (tables) (web-test http))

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
