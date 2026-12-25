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

;; Each case starts two Tunas. LINKED? gives the file a second link, so it
;; is written in place; with LATE?, the second Tuna opens the file before it
;; loads undo-log.
(define (check-next-start start steps end linked? late?)
  (set! homes (+ homes 1))
  (let* ([home (undo-log-test/logs:home-path (number->string homes))]
         [noted (lambda (name) (call-with-input-file (string-append home "/" name) read))])
    (mkdir home)
    (call-with-output-file (string-append home "/steps") (lambda (p) (write (list start steps end linked? late?) p)))
    (check-equal? (list (eq? (car end) 'exit) "") (start! home "restart/steps-first.ss"))
    (check-equal? '(#t "") (start! home "restart/steps-second.ss"))
    (if (eq? (car end) 'save-killed)
        (check-equal? (undo-log-test/steps:left-with-file (noted "left") (undo-log-test/logs:read-text (string-append home "/s.txt")) (noted "saves"))
                      (undo-log-test/steps:with-saved-text (noted "next")))
        (check-equal? (noted "left") (noted "next")))))

(property-cases 12)

(test "a Tuna started after one that exited or was killed shows the text as it was left, with its history"
  (check-property ([start (string-of undo-log-test/steps:letter 0 3)]
                   [steps (list-of (one-of undo-log-test/steps:edit (undo-log-test/steps:save-during undo-log-test/steps:edit)) 1 20)]
                   [end (weighted (cons 1 undo-log-test/steps:end) (cons 2 undo-log-test/steps:save-killed))]
                   [linked? boolean] [late? boolean])
    (check-next-start start steps end linked? late?)))

(test "a kill once a save wrote its file, by a rename or in place, gives back what was typed to an undo-log loaded before the file opens and after"
  (property-cases 1)
  (check-property ()
    (for-each
      (lambda (linked? late?) (check-next-start "a" '((type "b")) '(save-killed after-write ((type "c") (type "d"))) linked? late?))
      '(#f #t) '(#t #f))))
