#!tuna
(import (tuna) (test) (activities-garmin) (activities-garmin sync))

;; Another process holds the syncing, so this one asks its own made-up server
;; for nothing.
(test "a Tuna that finds another syncing asks for nothing"
  (options:set! activities-garmin/sync:host (getenv "GARMIN_OTHER"))
  (activities-garmin/sync:run! 'now)
  (activities-garmin/sync:wait!))
