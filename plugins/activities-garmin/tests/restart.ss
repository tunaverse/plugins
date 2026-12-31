#!tuna
(import (tuna) (test) (test-runner) (processes) (activities-garmin-test server))

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (activities-garmin-test/server:start! "--workouts" "12"))
(define home (string-append (getenv "HOME") "/restarted"))

(define (run file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(putenv "GARMIN_PORT" (number->string (activities-garmin-test/server:port server)))

(test "a Tuna stopped in the middle of the history goes on where it was"
  (mkdir home)
  (activities-garmin-test/server:control! server "fault" '("on" . "download") '("status" . 503) '("after" . 5) '("times" . -1))
  (run "restart/first.ss")
  (activities-garmin-test/server:control! server "clear-faults")
  (activities-garmin-test/server:control! server "clear-log")
  (run "restart/second.ss"))

(test "a refused key is still refused after a restart, and is neither sent nor said again"
  (activities-garmin-test/server:control! server "key" '("value" . "the-next-key-0123456789"))
  (run "restart/refused.ss")
  (activities-garmin-test/server:control! server "clear-log")
  (run "restart/after-refused.ss"))
