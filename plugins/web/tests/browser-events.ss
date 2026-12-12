(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables))

(tables:set! web:page-attributes "data-on:web-test-note__window" "@tunaEvent({type: 'note', text: evt.detail})")
(tables:set! web:page-attributes "data-on:web-test-other__window" "@tunaEvent({type: 'other', extra: evt.detail})")
(test-runner:wait-for-batch)

(define page (test-browser:open))

(define client (test-browser:client page))

(define noted '())

(define (taken!) (let ([l (reverse noted)]) (set! noted '()) l))

(tables:set! web:input-handlers "note"
  (lambda (c item)
    (when (eq? c client)
      (set! noted (cons (list (cdr (assoc "text" item)) (cdr (assoc "n" item))) noted)))))

(define (evaluate! expression)
  (test-browser:call
    (lambda () (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" expression) (cons "awaitPromise" #t))))))

(define (note! from to pause)
  (evaluate!
    (format "(async () => { for (let i = ~a; i <= ~a; i += 1) { window.dispatchEvent(new CustomEvent('web-test-note', {detail: i})); ~a } })()"
      from to (if pause (format "await new Promise((resolve) => setTimeout(resolve, ~a));" pause) ""))))

(test "the page's tunaEvent action posts each event once, with a number of its own from 1, and Tuna runs every one in the order made"
  (let ([late (web:late-events)])
    (note! 1 300 3)
    (test-runner:wait-until (lambda () (= 300 (length noted))))
    (check-equal? (map (lambda (i) (list (+ i 1) (+ i 1))) (iota 300)) (taken!))
    (check-equal? late (web:late-events))))

(test "an event's fields are those of its own item: none of the event before rides on it"
  (let ([seen #f])
    (tables:set! web:input-handlers "other" (lambda (c item) (void)))
    (tables:set! web:input-handlers "note" (lambda (c item) (set! seen item)))
    (evaluate! "window.dispatchEvent(new CustomEvent('web-test-other', {detail: 1})); window.dispatchEvent(new CustomEvent('web-test-note', {detail: 'two'}))")
    (test-runner:wait-until (lambda () seen))
    (check-equal? '(("type" . "note") ("text" . "two") ("n" . 302)) seen)))
