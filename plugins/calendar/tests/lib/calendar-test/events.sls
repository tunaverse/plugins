#!tuna
(plugin (calendar-test events))
(import (calendar event) (calendar store) (sqlite)
        (only (datetime) make-plain-date make-plain-date-time plain-date-time->zoned-date-time time-zone current-instant))

(define zone "Europe/London")

(define (day month d) (make-plain-date 2027 month d))

(define (at month d hour minute)
  (plain-date-time->zoned-date-time (make-plain-date-time 2027 month d hour minute) (time-zone zone)))

(define (data title start end)
  "Returns the iCalendar data of an event of TITLE from START to END."
  (calendar/event:text
    (calendar/event:new (string-append title "@calendar.example") (current-instant) title "" start end)))

(define (add! title start end)
  (calendar/store:add! (calendar/store:calendar-id (calendar/store:default-calendar)) (data title start end)))

(define (titles from to) (map calendar/store:occurrence-title (calendar/store:events from to)))

(define (reason c)
  "Returns the words of the error C."
  (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (condition-message c)))

(define (die!)
  "Kills this Tuna where it stands."
  (system (format "kill -9 ~a" (get-process-id)))
  (sleep (make-time 'time-duration 0 10)))

(define (intact?)
  "Returns whether SQLite finds the calendar's database whole."
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (let ([result (sqlite-value db "pragma integrity_check")])
      (sqlite-close db)
      (string=? "ok" result))))
