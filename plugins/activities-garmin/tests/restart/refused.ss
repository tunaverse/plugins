#!tuna
(import (tuna) (test) (echo-area) (activities-fit) (activities-garmin) (activities-garmin sync) (activities-garmin-test server))

(test "Garmin refuses the key that was accepted before"
  (options:set! activities-garmin/sync:host
    (activities-garmin-test/server:host (activities-garmin-test/server:attach (string->number (getenv "GARMIN_PORT")))))
  (activities-garmin/sync:check!)
  (activities-garmin/sync:wait!)
  (check-equal? #t (cdr (assq 'refused (activities-garmin/sync:status)))))
