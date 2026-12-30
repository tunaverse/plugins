#!tuna
(import (tuna) (test) (test-runner) (calendar) (calendar store) (calendar sync)
        (calendar-test server) (calendar-test account) (calendar-test sides))

(putenv "TZ" "Europe/London")

(define server
  (calendar-test/server:attach (call-with-input-file (string-append (getenv "HOME") "/port") read)))
(calendar-test/sides:attach! server)

(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define expected '("Changed" "Changed there" "New"))

(test "a Tuna started after one was killed while sending ends with each event once on both sides"
  (calendar/store:open!)
  (calendar-test/account:sync!)
  (calendar-test/account:sync!)
  (check-equal? expected (calendar-test/sides:server-titles))
  (check-equal? expected (calendar-test/sides:titles))
  (check-equal? #t (calendar-test/sides:agreement server)))
