#!tuna
(import (tuna) (test) (property) (test-runner) (processes) (undo-log-test logs) (undo-log-test steps))

(define homes 0)

(define (start! home configuration)
  (test-runner:make-home! home configuration)
  (let-values ([(status output errors)
                (processes:run (car (command-line)) '() ""
                  (processes:options [directory home] [environment (test-runner:home-environment home)] [separate-stderr #t]))])
    (assume (undo-log-test/steps:writes-finished? (utf8->string errors)))
    (list (eqv? status 0) (utf8->string errors))))

;; Each case starts two Tunas.
(property-cases 10)

(test "a Tuna started after one that exited or was killed shows the text as it was left, with its history"
  (check-property ([start (string-of undo-log-test/steps:letter 0 3)]
                   [steps (list-of (one-of undo-log-test/steps:edit (undo-log-test/steps:save-during undo-log-test/steps:edit)) 1 20)]
                   [end undo-log-test/steps:end])
    (set! homes (+ homes 1))
    (let* ([home (undo-log-test/logs:home-path (number->string homes))]
           [noted (lambda (name) (call-with-input-file (string-append home "/" name) read))])
      (mkdir home)
      (call-with-output-file (string-append home "/steps") (lambda (p) (write (list start steps end) p)))
      (check-equal? (list (eq? (car end) 'exit) "") (start! home "restart/steps-first.ss"))
      (check-equal? '(#t "") (start! home "restart/steps-second.ss"))
      (check-equal? (noted "left") (noted "next")))))
