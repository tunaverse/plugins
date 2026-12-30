#!tuna
(plugin (calendar-test account))
(import (calendar store) (calendar accounts) (calendar caldav) (calendar sync) (calendar-test server) (calendar-test feed)
        (test-runner) (test-user)
        (only (datetime) make-plain-date))

(define user "robin")
(define password "correct-horse-battery")

(define (two-calendars! server)
  "Gives SERVER a calendar Work and a read-only one Team."
  (calendar-test/server:reset! server)
  (calendar-test/server:calendar! server "work" "name=Work" "color=%23FF9500FF" "shared=1")
  (calendar-test/server:calendar! server "team" "name=Team" "writable=0"))

(define (put! server calendar name title day)
  "Puts on SERVER an event of TITLE at noon on DAY, such as 0310 in 2027."
  (calendar-test/server:event! server calendar name
    (calendar-test/feed:event name title (string-append "2027" day "T120000Z") (string-append "2027" day "T130000Z"))))

(define (add! server)
  "Adds the account of SERVER with all its calendars, two-way, and returns it."
  (let ([url (calendar-test/server:url server "/")] [host (calendar-test/server:host server)])
    (let ([session (calendar/accounts:session (list host) user password)])
      (let-values ([(home addresses calendars) (calendar/caldav:discover session url)])
        (let ([id (calendar/accounts:add! "Home" url user home (list host) addresses (calendar/caldav:mails-guests? session home)
                    (map calendar/sync:listed-calendar calendars) '() password)])
          (calendar/caldav:session-close! session)
          (calendar/store:set-two-way! id #t)
          (calendar/store:account id))))))

(define (sync!)
  "Runs a sync as G does, and waits for it to end."
  (calendar/sync:run-now!)
  (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?)))))

(define (titles)
  "Returns the titles of the events of 2027, in order."
  (map calendar/store:occurrence-title
    (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1))))
