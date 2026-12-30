#!tuna
(import (tuna) (test) (test-user) (test-runner) (chai-test) (chai client) (chai records) (chai) (chat) (chat conversation) (chat-test))

(chai-test:serve! "(options:set! stand-in:pause 0.2)")

(define s (chai-test:started))

(define (times text part)
  (let loop ([i 0] [n 0])
    (cond
      [(> (+ i (string-length part)) (string-length text)) n]
      [(string=? (substring text i (+ i (string-length part))) part) (loop (+ i 1) (+ n 1))]
      [else (loop (+ i 1) n)])))

(test "Chai ended while a reply comes in is started again, and the reply is there once"
  (chai-test:say! (chai-test:script "alpha beta gamma delta epsilon zeta eta theta"))
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "alpha beta")))
  (chai-test:stop-chai!)
  (chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "theta\n")))
  (chai-test:done s)
  (check-equal? 1 (times (chai-test:shown s) "alpha beta gamma delta epsilon zeta eta theta\n"))
  (check-equal? 0 (times (chai-test:shown s) "Connecting")))

(test "a message sent while Chai is not there starts it, and is sent once"
  (chai-test:stop-chai!)
  (chai-test:waiting-for (lambda () #t))
  (chai-test:ask-and-wait! s "after the stop")
  (check-equal? 1 (times (chai-test:shown s) "You said: after the stop")))

(test "Restart Chai of the menu reads the configuration anew"
  (chai-test:configure! "(options:set! stand-in:pause 0.01)" "(options:set! models:effort \"low\")")
  (test-user:press! "C-c C-p X")
  (chai-test:waiting-for (lambda () (equal? "low" (chai/client:effort-of s)))))
