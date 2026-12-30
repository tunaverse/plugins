#!tuna
(import (tuna) (test) (options) (sqlite) (calendar store) (calendar-test events))

(options:set! calendar/store:zone "Europe/London")

(define die! calendar-test/events:die!)

(test "killed after the events are moved off this computer, before the commit"
  (calendar/store:open!)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute-script db
      "insert into account (kind, name, url, user, hosts, addresses, mails) values ('caldav', 'Home', '', '', '', '', 0);
       insert into calendar (account, url, name, writable, sync) values (last_insert_rowid(), 'https://dav.example/work/', 'Work', 1, 0)")
    (sqlite-close db))
  (calendar/store:refresh!)
  (calendar/store:set-two-way! (calendar/store:account-id (car (calendar/store:synced-accounts))) #t)
  (advice-add! calendar/store:%wait-for! (lambda (next . args) (die!)))
  (calendar/store:move-local-events!
    (calendar/store:calendar-id (find (lambda (c) (equal? "Work" (calendar/store:calendar-name c))) (calendar/store:calendars)))))
