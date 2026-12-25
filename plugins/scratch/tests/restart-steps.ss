#!tuna
(import (tuna) (test) (property) (test-runner) (undo-log-test steps))

(define homes 0)

;; Each case starts two Tunas.
(property-cases 8)

(test "a scratch buffer comes back as it was left, with its history, after an exit or a kill"
  (check-property ([steps (list-of undo-log-test/steps:edit 1 20)] [end undo-log-test/steps:end])
    (set! homes (+ homes 1))
    (let* ([home (format "~a/~a" (getenv "HOME") homes)]
           [noted (lambda (name) (call-with-input-file (string-append home "/" name) read))])
      (test-runner:make-home! home)
      (call-with-output-file (string-append home "/steps") (lambda (p) (write (list steps end) p)))
      (let-values ([(status errors) (test-runner:run-file "restart/steps-first.ss" home)])
        (assume (undo-log-test/steps:writes-finished? errors))
        (if (eq? (car end) 'exit)
            (check-equal? '(0 "") (list status errors))
            (check-equal? 137 status)))
      (let-values ([(status errors) (test-runner:run-file "restart/steps-second.ss" home)])
        (assume (undo-log-test/steps:writes-finished? errors))
        (check-equal? '(0 "") (list status errors)))
      (check-equal? (noted "left") (noted "next")))))
