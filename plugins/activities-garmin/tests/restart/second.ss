#!tuna
(import (tuna) (test) (activities store) (activities-fit) (activities-garmin) (activities-garmin sync) (activities-garmin-test server))

(define server (activities-garmin-test/server:attach (string->number (getenv "GARMIN_PORT"))))

(test "the rest is fetched, and nothing a second time"
  (options:set! activities-garmin/sync:host (activities-garmin-test/server:host server))
  (activities-garmin/sync:start!)
  (activities-garmin/sync:run! 'now)
  (activities-garmin/sync:wait!)
  (check-equal? 12 (cdr (assq 'held (activities-garmin/sync:status))))
  (check-equal? 12 (length (activities/store:activities)))
  (check-equal? 7 (length (filter (lambda (line)
                                    (and (> (string-length line) 28)
                                         (string=? "GET /download-service/files/" (substring line 0 28))))
                            (activities-garmin-test/server:requests server)))))
