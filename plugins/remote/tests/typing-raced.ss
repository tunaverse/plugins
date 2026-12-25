#!tuna
(import (tuna) (test) (test-runner) (test-user) (timers) (jobs) (terminal) (remote-test) (remote-test typing)
        (prefix (only (chezscheme) sleep make-time) chez:))

(remote-test:set-up!)
(remote-test:answer! (lambda () #t))

(test "a key sent while the main thread has yet to hear that the server was replaced is told of, and nothing follows it"
  (let ([t (remote-test/typing:keeper! "raced")] [step 'connected])
    ;; The line's thread has the new server's greeting as this returns.
    (define (race next j v)
      (next j v)
      (when (and (vector? v) (eq? step (vector-ref v 0)))
        (case step
          [(connected) (set! step 'heard)]
          [else
           (set! step #f)
           (chez:sleep (chez:make-time 'time-duration 500000000 0))
           (terminal:send! t "b")])))
    (timers:sleep 1)
    (advice-add! jobs:send! race)
    (test-runner:reports-during
      (lambda ()
        (remote-test:kill-server!)
        (test-runner:wait-until (lambda () (not step)))
        (timers:sleep 3)
        (remote-test/typing:type! "c")
        (timers:sleep 1)))
    (advice-remove! jobs:send! race)
    (check-equal? '(#t "") (list (remote-test/typing:shown? "1 key did not reach box") (remote-test/typing:reached "raced")))))

(remote-test:clean-up! (getenv "HOME"))
