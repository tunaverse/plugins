#!tuna
(import (tuna) (test) (test-runner) (web) (haml) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))

(define p (web-test/http:page))
(web-test/http:connect! p)
(define c (car (web:clients)))

(define ran '())
(define (taken!) (let ([l (reverse ran)]) (set! ran '()) l))

(tables:set! web:input-handlers "note" (lambda (client item) (set! ran (cons (cdr (assoc "n" item)) ran))))
(tables:set! web:input-handlers "told" (lambda (client item) (set! ran (cons (list 'told (cdr (assoc "r" item))) ran))))
(test-runner:wait-for-batch)

(define (post! body) (web-test/http:status (web-test/http:post "/input" '() body)))

(define id (web-test/http:id p))

(define screens 0)

(define (send-screen!)
  (set! screens (+ screens 1))
  (web:send-screen! c (haml (:p (number->string screens))) "Tuna")
  screens)

(define (next-screen)
  (let ([e (web-test/http:next p)])
    (if (and (pair? e) (eq? (car e) 'screen)) e (next-screen))))

(define in-flight
  (begin (send-screen!) (cadr (next-screen))))

;; A screen waits while the one before it is in flight, and a later one
;; takes a waiting one's place. So with a screen in flight, of two sent
;; after BODY was posted the page gets the first only if the post
;; acknowledged the one in flight. The clock is held, or the waiting
;; screen would go when its wait ran out.
(define (refused? body)
  (let ([count (web:refused-posts)])
    (and (eqv? 204 (post! body))
         (begin (test-runner:wait-for-batch) #t)
         (null? (taken!))
         (fx= (web:refused-posts) (fx+ count 1))
         (begin (send-screen!) #t)
         (let ([last (send-screen!)])
           (web-test/http:confirm! p in-flight)
           (let ([e (next-screen)])
             (set! in-flight (cadr e))
             (equal? (cadddr e) `((p ,(number->string last)))))))))

(define (fields . more)
  (apply string-append "{\"client\": \"" id "\", \"applied\": " (number->string in-flight) more))

(define note "\"event\": {\"type\": \"note\", \"n\": 1}")

(define told "\"report\": {\"type\": \"told\", \"r\": 1}")

;; Each body names the screen in flight when its turn comes, so the cases
;; run in the order written, which the arguments of a call do not.
(define (refused-of cases)
  (let loop ([cases cases] [refused '()])
    (if (null? cases)
        (reverse refused)
        (loop (cdr cases) (if (refused? ((cdar cases))) (cons (caar cases) refused) refused)))))

(define-syntax refusals
  (syntax-rules ()
    [(_ [name body] ...)
     (begin
       (timers:hold-clock!)
       (check-equal? '(name ...) (refused-of (list (cons 'name (lambda () body)) ...)))
       (timers:release-clock!))]))

(test "a post whose body is not JSON, or is no object, or gives a key twice, or has a key that is not a post's, is refused: it is counted, it runs nothing and it acknowledges no screen"
  (refusals
    [not-json "not json"]
    [array "[1, 2]"]
    [number "7"]
    [key-twice (fields ", \"applied\": " (number->string in-flight) "}")]
    [unknown-key (fields ", \"extra\": 1}")]
    [unknown-key-with-input (fields ", \"after\": 0, " note ", \"_inputs\": 1}")]))

(test "a post whose client is no string, or whose applied is missing, null, negative, no integer or the number of a screen not yet sent, is refused"
  (refusals
    [client-number (format "{\"client\": 7, \"applied\": ~a}" in-flight)]
    [client-null (format "{\"client\": null, \"applied\": ~a}" in-flight)]
    [client-missing (format "{\"applied\": ~a}" in-flight)]
    [applied-missing (format "{\"client\": \"~a\"}" id)]
    [applied-missing-with-input (format "{\"client\": \"~a\", \"after\": 0, ~a}" id note)]
    [applied-null (format "{\"client\": \"~a\", \"applied\": null}" id)]
    [applied-negative (format "{\"client\": \"~a\", \"applied\": -1}" id)]
    [applied-fraction (format "{\"client\": \"~a\", \"applied\": ~a.5}" id in-flight)]
    [applied-unsent (format "{\"client\": \"~a\", \"applied\": ~a}" id (+ in-flight 1))]
    [applied-unsent-with-input (format "{\"client\": \"~a\", \"applied\": ~a, \"after\": 0, ~a}" id (+ in-flight 1) note)]))

(test "a post whose after is missing, null or negative beside an item, or present with no item, is refused"
  (refusals
    [after-missing (fields ", " note "}")]
    [after-null (fields ", \"after\": null, " note "}")]
    [after-negative (fields ", \"after\": -1, " note "}")]
    [after-alone (fields ", \"after\": 0}")]))

(test "a post whose item is no object, or that has both an input and a report, or whose numbers do not count from 1, is refused"
  (refusals
    [event-number (fields ", \"after\": 0, \"event\": 5}")]
    [event-array (fields ", \"after\": 0, \"event\": [1]}")]
    [event-null (fields ", \"after\": 0, \"event\": null}")]
    [event-null-beside-report (fields ", \"after\": 0, \"event\": null, " told "}")]
    [report-null-beside-event (fields ", \"after\": 0, \"report\": null, " note "}")]
    [both (fields ", \"after\": 0, " note ", " told "}")]
    [n-missing (fields ", \"after\": 0, \"event\": {\"type\": \"note\"}}")]
    [n-null (fields ", \"after\": 0, \"event\": {\"type\": \"note\", \"n\": null}}")]
    [n-zero (fields ", \"after\": 0, \"event\": {\"type\": \"note\", \"n\": 0}}")]
    [n-fraction (fields ", \"after\": 0, \"event\": {\"type\": \"note\", \"n\": 1.5}}")]
    [r-zero (fields ", \"after\": 0, \"report\": {\"type\": \"told\", \"r\": 0}}")]
    [r-null (fields ", \"after\": 0, \"report\": {\"type\": \"told\", \"r\": null}}")]
    [q-zero (fields ", \"after\": 0, \"report\": {\"type\": \"told\", \"r\": 1, \"q\": 0}}")]
    [q-null (fields ", \"after\": 0, \"report\": {\"type\": \"told\", \"r\": 1, \"q\": null}}")]))

(test "the input and the report whose numbers the refused posts gave still run, each once"
  (let ([count (web:refused-posts)])
    (check-equal? 204 (post! (fields ", \"after\": 0, " note "}")))
    (check-equal? 204 (post! (fields ", \"after\": 1, " told "}")))
    (test-runner:wait-for-batch)
    (check-equal? '(1 (told 1)) (taken!))
    (check-equal? count (web:refused-posts))))

(test "a well-formed post that names no client of Tuna's gets 204 and is not counted as refused; a malformed one is"
  (let ([count (web:refused-posts)])
    (check-equal? '(204 204)
      (list (post! "{\"client\": \"nobody\", \"applied\": 0}")
            (post! (string-append "{\"client\": \"nobody\", \"applied\": 0, \"after\": 0, " note "}"))))
    (check-equal? count (web:refused-posts))
    (check-equal? 204 (post! "{\"client\": \"nobody\", \"applied\": 0, \"extra\": 1}"))
    (check-equal? (+ count 1) (web:refused-posts))
    (test-runner:wait-for-batch)
    (check-equal? '() (taken!))))
