#!tuna
(import (tuna) (test) (test-runner) (activities-fit) (activities-garmin) (activities-garmin sync) (activities-garmin-test server))

(test "the history is begun"
  (options:set! activities-garmin/sync:host
    (activities-garmin-test/server:host (activities-garmin-test/server:attach (string->number (getenv "GARMIN_PORT")))))
  (let-values ([(kind text) (activities-garmin/sync:try-key! activities-garmin-test/server:key)])
    (check-equal? 'accepted kind))
  (activities-garmin/sync:wait!)
  (check-equal? 5 (cdr (assq 'held (activities-garmin/sync:status)))))
