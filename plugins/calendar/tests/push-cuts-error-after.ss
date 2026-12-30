#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar sync)
        (calendar-test sides) (calendar-test cuts)
        (processes))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(calendar-test/sides:start!)

;; A test sends when it says, not two seconds after a change.
(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define server (calendar-test/sides:server))
(define mode! calendar-test/sides:mode!)
(define cuts calendar-test/cuts:cuts)

(test "an error for an answer to each request, done all the same, loses nothing and sends nothing twice"
  (calendar-test/cuts:wrongs "error-after"))
