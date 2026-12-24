#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables) (timers))

(tables:set! web:page-attributes "data-on:web-test-note__window" "@tunaEvent({type: 'note', text: evt.detail})")
(tables:set! web:page-attributes "data-on:web-test-other__window" "@tunaEvent({type: 'other', extra: evt.detail})")
(tables:set! web:page-attributes "data-on:web-test-told__window" "@tunaReport({type: 'told', ...evt.detail})")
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

;; The clock is held, or the number of a post that reached Tuna a tenth
;; of a second after a later one would be passed over.
(test "the page's tunaEvent action posts each event once, with a number of its own from 1, and Tuna runs every one in the order made"
  (let ([late (web:late-events)])
    (timers:hold-clock!)
    (note! 1 300 3)
    (test-runner:wait-until (lambda () (= 300 (length noted))))
    (timers:release-clock!)
    (check-equal? (map (lambda (i) (list (+ i 1) (+ i 1))) (iota 300)) (taken!))
    (check-equal? late (web:late-events))))

(test "an event's fields are those of its own item: none of the event before rides on it"
  (let ([seen #f])
    (tables:set! web:input-handlers "other" (lambda (c item) (void)))
    (tables:set! web:input-handlers "note" (lambda (c item) (set! seen item)))
    (evaluate! "window.dispatchEvent(new CustomEvent('web-test-other', {detail: 1})); window.dispatchEvent(new CustomEvent('web-test-note', {detail: 'two'}))")
    (test-runner:wait-until (lambda () seen))
    (check-equal? '(("type" . "note") ("text" . "two") ("n" . 302)) seen)))

;; The page answers once the command waits, as it does when the
;; command's screen tells it what to answer.
(test "the page's tunaReport action numbers reports apart from inputs, and a command that awaits an answer of the page gets it ahead of the page's inputs before it, which run once the command has ended"
  (let ([ran '()] [question #f])
    (tables:set! web:input-handlers "note" (lambda (c item) (set! ran (cons (list (cdr (assoc "text" item)) (cdr (assoc "n" item))) ran))))
    (tables:set! web:input-handlers "told" (lambda (c item) (set! ran (cons (list 'told (cdr (assoc "r" item))) ran))))
    (tables:set! web:input-handlers "other"
      (lambda (c item)
        (let ([answer (web:await c 'other (lambda (q) (set! question q)))])
          (set! ran (cons (list 'answered (cdr (assoc "q" answer)) (cdr (assoc "r" answer))) ran)))))
    (evaluate! "window.dispatchEvent(new CustomEvent('web-test-other', {detail: 2})); window.dispatchEvent(new CustomEvent('web-test-note', {detail: 'before'}))")
    (test-runner:wait-until (lambda () question))
    (test-runner:wait-for-batch)
    (check-equal? '() ran)
    (evaluate! (format "window.dispatchEvent(new CustomEvent('web-test-told', {detail: {}})); window.dispatchEvent(new CustomEvent('web-test-told', {detail: {q: ~a}})); window.dispatchEvent(new CustomEvent('web-test-note', {detail: 'after'}))" question))
    (test-runner:wait-until (lambda () (= 4 (length ran))))
    (let ([ran (reverse ran)] [after-answer (lambda (ran) (cdr (member `(answered ,question 2) ran)))])
      (check (member '(told 1) ran))
      (check-equal? '(("before" 304) ("after" 305)) (remove '(told 1) (after-answer ran))))))
