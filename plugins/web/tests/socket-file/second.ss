#!tuna
(import (tuna) (test) (test-runner) (web) (options) (web-test http))

(define first-socket (call-with-input-file (string-append (getenv "HOME") "/first-socket") read))

(test-runner:wait-for-batch)

(define (reported-by thunk)
  (map (lambda (c) (apply format (condition-message c) (condition-irritants c)))
       (test-runner:reports-during (lambda () (thunk) (test-runner:wait-for-batch)))))

(test "a socket file another Tuna listens on is reported, and web listens nowhere until the option is set again"
  (check-equal? (list (format "another server listens on ~a" first-socket))
    (reported-by (lambda () (options:set! web:socket-file first-socket))))
  (check-equal? #f (web:url))
  (options:set! web:socket-file "~/own.sock")
  (test-runner:wait-for-batch)
  (check (file-exists? (string-append (getenv "HOME") "/own.sock") #f)))
