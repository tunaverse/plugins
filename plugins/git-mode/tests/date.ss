#!tuna
(import (tuna) (test) (git-mode))

;; The pinned dates fall on this zone's daylight-saving days.
(putenv "TZ" "America/New_York")

(test "git-mode:date gives a commit's date and clock in the local zone, across daylight-saving days and a new year"
  (check-equal? '("1969-12-31 19:00" "2020-09-13 08:26" "2026-03-08 01:59" "2026-03-08 03:00" "2026-11-01 01:30" "2026-11-01 01:30"
                  "2026-12-31 23:59" "2027-01-01 00:00")
    (map git-mode:date '(0 1600000000 1772953199 1772953200 1793511000 1793514600 1798779599 1798779600))))

(test "git-mode:date gives UTC when TZ names no zone, as libc does"
  (putenv "TZ" "Europe/Nowhere")
  (check-equal? "2020-09-13 12:26" (git-mode:date 1600000000))
  (putenv "TZ" "America/New_York"))
