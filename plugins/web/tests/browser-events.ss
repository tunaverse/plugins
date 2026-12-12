(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (tables) (timers))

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
(test "a command that awaits an event of the page gets it ahead of the page's events before it, which run once the command has ended"
  (let ([ran '()] [waiting? #f])
    (tables:set! web:input-handlers "note" (lambda (c item) (set! ran (cons (cdr (assoc "text" item)) ran))))
    (tables:set! web:input-handlers "other"
      (lambda (c item)
        (set! waiting? #t)
        (let ([answer (web:await c "note" "text" "answer")])
          (set! ran (cons (list 'awaited (cdr (assoc "text" answer)) (cdr (assoc "n" answer))) ran)))))
    (evaluate! "window.dispatchEvent(new CustomEvent('web-test-other', {detail: 2})); window.dispatchEvent(new CustomEvent('web-test-note', {detail: 'before'}))")
    (test-runner:wait-until (lambda () waiting?))
    (test-runner:wait-for-batch)
    (check-equal? '() ran)
    (evaluate! "for (const text of ['answer', 'after']) window.dispatchEvent(new CustomEvent('web-test-note', {detail: text}))")
    (test-runner:wait-until (lambda () (= 3 (length ran))))
    (check-equal? '((awaited "answer" 305) "before" "after") (reverse ran))))
