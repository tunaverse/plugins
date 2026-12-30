#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(test "the events on this computer are all there, and none was copied"
  (calendar/store:open!)
  (check-equal? 2 (calendar/store:local-events))
  (check-equal? '("Safe" "Committed") (calendar-test/events:titles (calendar-test/events:day 3 10) (calendar-test/events:day 3 11)))
  (check (calendar-test/events:intact?)))
