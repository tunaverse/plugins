#!tuna
(import (tuna) (test) (test-user) (test-runner) (layout) (tables) (ui) (minibuffer) (echo-area) (status-bar))

(define laptop (test-user:client))

(define phone (test-user:open-client))

(define (bar client)
  (test-user:settle)
  (car (test-user:elements (car (test-user:elements (test-user:screen client) "layout-page")) "status-bar")))

(define texts
  (case-lambda
    [() (texts laptop)]
    [(client) (map test-user:element-text (test-user:elements (bar client) "status-bar-segment"))]))

(define (echo) (test-user:element-text (car (test-user:elements (bar laptop) "echo-area-message"))))

(ui:define-segment first-placed (show (lambda (client) "first")))
(ui:define-segment second-placed (show (lambda (client) "second")))
(ui:define-segment earlier (show (lambda (client) "earlier")))
(ui:define-segment on-phone (show (lambda (client) (and (eq? client phone) "phone"))))

(define-syntax with-placed
  (syntax-rules ()
    [(_ ([segment place] ...) body1 body2 ...)
     (begin
       (tables:set! status-bar:segments segment place) ...
       body1 body2 ...
       (tables:remove! status-bar:segments segment) ...)]))

(test "the bar holds the echo area, drawn once, below the screen"
  (echo-area:message! "Hello")
  (check-equal? "Hello" (echo))
  (let ([page (car (test-user:elements (test-user:screen laptop) "layout-page"))])
    (check-equal? 1 (length (test-user:elements page "echo-area")))
    (check-equal? '() (test-user:elements (car (test-user:elements page "layout-page-screen")) "status-bar")))
  (check-equal? '() (texts)))

(test "segments stand on their side by number, equal numbers in the order first placed, and the right side is drawn from its outer end"
  (with-placed ([first-placed (status-bar:right 20)] [second-placed (status-bar:right 20)] [earlier (status-bar:right 1.5)])
    (check-equal? '("second" "first" "earlier") (texts))
    (tables:set! status-bar:segments second-placed (status-bar:left 30))
    (tables:set! status-bar:segments earlier (status-bar:left 10))
    (check-equal? '("earlier" "second" "first") (texts))))

(test "a segment is given the client, and one with nothing to say is not drawn"
  (with-placed ([on-phone (status-bar:right 10)])
    (check-equal? '(() ("phone")) (list (texts laptop) (texts phone)))))

(define failing? #t)

(ui:define-segment flaky (show (lambda (client) (if failing? (error 'flaky "it broke") "fine"))))

(test "a segment that raises is reported once for each client and is not drawn, and what is no place is reported"
  (with-placed ([flaky (status-bar:right 10)] [earlier 5])
    (check-equal? '("it broke" "it broke" "not a place")
      (sort string<? (map condition-message (test-runner:reports-during (lambda () (test-user:settle) (test-user:settle))))))
    (check-equal? '() (texts))
    (set! failing? #f)
    (check-equal? '("fine") (texts))))

(test "status-bar:left and status-bar:right take a real number"
  (for-each
    (lambda (place who)
      (check-raises (lambda (c) (and (assertion-violation? c) (eq? who (condition-who c)))) (place "10")))
    (list status-bar:left status-bar:right) '(status-bar:left status-bar:right)))
