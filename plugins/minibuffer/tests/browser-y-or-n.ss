#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (views) (echo-area) (editing) (minibuffer) (commands) (keys) (views-test settled))

(define phone (test-browser:open (page-options [width 390] [height 700])))

(define (evaluate js) (views-test/settled:evaluate phone js))

(define answers '())
(commands:define-command (ask-one-key) "Asks a y-or-n question." (set! answers (cons (minibuffer:ask-y-or-n "Clear the route? ") answers)))
(keys:bind! keys:global "C-c l" ask-one-key)

(define (middle selector)
  (let ([p (evaluate (format "(() => { const r = document.querySelector('~a').getBoundingClientRect(); return [r.left + Math.max(2, r.width / 2), r.top + r.height / 2]; })()" selector))])
    (make-point (vector-ref p 0) (vector-ref p 1))))

(define (tap! selector)
  (test-browser:touch-down! phone 1 (middle selector))
  (test-browser:touch-up! phone 1)
  (test-browser:wait-for-applied phone))

(test-browser:emulate-touch! phone)

(test "a finger's taps on a y-or-n question say nothing, and the phone's keyboard answers it"
  (test-browser:press! phone "C-c l")
  (test-runner:wait-until minibuffer:current-prompt)
  (test-browser:wait-for-applied phone)
  (tap! ".minibuffer-question")
  (tap! ".minibuffer-input")
  (test-browser:call (lambda () (cdp-call (page-session phone) "Input.insertText" (list (cons "text" "y")))))
  (test-runner:wait-until (lambda () (pair? answers)) (lambda () answers))
  (check-equal? '(#t) answers)
  (check-equal? "Clear the route? (y or n) y" (echo-area:current-message)))
