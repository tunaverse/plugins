#!tuna
(plugin (remote-test homes))
(import (test) (test-runner) (remote-test))

;; The home of the Tunas of one test, each of which runs one file.
(define (made name)
  (let ([home (string-append (getenv "HOME") "/" name)])
    (test-runner:make-home! home "dead-terminal/init.ss")
    home))

(define (passes file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? '(0 "") (list status errors))))

(define (dies file home)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 137 status)))

(define (kept home name) (remote-test:read-text (string-append home "/" name)))

(define (id-of home) (path-last (kept home "shell-id")))
