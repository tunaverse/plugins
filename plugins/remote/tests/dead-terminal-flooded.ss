#!tuna
(import (tuna) (test) (test-runner) (timers) (remote-test))

;; How many pieces of 250 KB the shell there has written, of which 263 come
;; just before the 64 MB.
(define (written home)
  (let ([n (call-with-input-file (string-append home "/box/written") read)]) (if (fixnum? n) n 0)))

(test "what a shell on another computer writes while no Tuna reads is kept, up to 64 MB, and all of it comes"
  (let ([home (string-append (getenv "HOME") "/flooded")])
    (test-runner:make-home! home "dead-terminal/init.ss")
    (let-values ([(status errors) (test-runner:run-file "dead-terminal/flooding.ss" home)])
      (check-equal? 137 status))
    ;; The server of the Tuna that died still holds the connection, whose
    ;; silence the holder waits out.
    (timers:sleep 20)
    (test-runner:wait-until (lambda () (<= 263 (written home))) (lambda () (written home)))
    (let-values ([(status errors) (test-runner:run-file "dead-terminal/flooded.ss" home)])
      (check-equal? '(0 "") (list status errors)))
    (remote-test:clean-up! home)))
