#!tuna
(import (tuna) (test) (test-runner) (web) (tables) (timers) (web-test http))

(web-test/http:use-url! (lambda () (web:url)))
(test-runner:wait-until (lambda () (web:url)))
(define page (web-test/http:page))
(web-test/http:connect! page)

(define draws 0)

(test "a screen too large to send is not tried again at each batch after an input"
  (tables:set! web:input-handlers "noop" (lambda (client item) (void)))
  (let ([big (make-bytevector (* 5 1024 1024) 120)] [warnings 0])
    (advice-add! report (lambda (next . args) (set! warnings (+ warnings 1))))
    (advice-add! batch-ended
      (lambda (next)
        (next)
        (set! draws (+ draws 1))
        (for-each (lambda (c) (web:send-screen! c big "Tuna")) (web:clients))))
    (timers:sleep 1)
    (set! draws 0)
    (web-test/http:send! page '(("type" . "noop")))
    (timers:sleep 1)
    (check (> warnings 0))
    (check (< draws 20))))
