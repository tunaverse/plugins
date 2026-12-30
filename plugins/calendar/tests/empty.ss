#!tuna
(import (tuna) (test) (test-user) (calendar) (calendar store) (calendar screen) (calendar-test events) (calendar-test page)
        (command-picker) (completion) (minibuffer))

(putenv "TZ" "Europe/London")

(test "open an empty calendar: point rests on today's mark, and c makes an event that day"
  (calendar/screen:show!)
  (calendar-test/page:wait-until (lambda () (calendar-test/page:at-point 'key)))
  (let ([today (calendar-test/page:iso (calendar-test/page:today))])
    (check-equal? (string-append "m " today " ") (calendar-test/page:at-point 'key))
    (calendar-test/page:press! "c")
    (calendar-test/page:type! "nap")
    (calendar-test/page:press! "RET")
    (calendar-test/page:wait-until (lambda () (equal? "nap" (calendar-test/page:on))))
    (check-equal? today (calendar-test/page:at-point 'day))))
