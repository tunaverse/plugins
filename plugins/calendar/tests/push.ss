#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar accounts) (calendar sync) (calendar caldav)
        (calendar event) (calendar-test server) (calendar-test account) (calendar-test sides)
        (processes)
        (only (datetime) make-plain-date))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(calendar-test/sides:start!)

;; A test sends when it says, not two seconds after a change.
(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define server (calendar-test/sides:server))
(define sync! calendar-test/sides:sync!)
(define fresh! calendar-test/sides:fresh!)
(define with-sent! calendar-test/sides:with-sent!)
(define make! calendar-test/sides:make!)
(define rename! calendar-test/sides:rename!)
(define edit! calendar-test/sides:edit!)
(define delete! calendar-test/sides:delete!)
(define titles calendar-test/sides:titles)
(define id calendar-test/sides:id)
(define state calendar-test/sides:state)
(define mode! calendar-test/sides:mode!)
(define log calendar-test/sides:log)
(define clear! calendar-test/sides:clear!)
(define count-of calendar-test/sides:count-of)
(define writes calendar-test/sides:writes)
(define said? calendar-test/sides:said?)
(define contains? calendar-test/sides:contains?)
(define server-titles calendar-test/sides:server-titles)
(define server-change! calendar-test/sides:server-change!)
(define server-delete! calendar-test/sides:server-delete!)
(define (agree!) (check-equal? #t (calendar-test/sides:agreement server)))
(define (data-of title) (utf8->string (calendar/store:data (id title))))
(test "a new event is sent once, under If-None-Match, and what the server holds is what is kept"
  (fresh!)
  (make! "Lunch" 3 10 12)
  (check-equal? 'waiting (state "Lunch"))
  (check-equal? 1 (calendar/store:waiting))
  (sync!)
  (check-equal? 1 (count-of "PUT"))
  (check-equal? '("Lunch") (server-titles))
  (check-equal? #f (state "Lunch"))
  (check-equal? 0 (calendar/store:waiting))
  (agree!)
  (clear!)
  (sync!)
  (check-equal? 0 (writes)))

(define %odd
  (string-append "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Other//EN\r\nX-WR-CALNAME:Odd\r\nBEGIN:VEVENT\r\nUID:odd\r\n"
    "DTSTAMP:20270101T000000Z\r\nDTSTART:20270320T090000Z\r\nDTEND:20270320T100000Z\r\nSUMMARY:Odd one\r\n"
    "X-ODD;P=\"a;b\";Q=c:x\\,y\r\nATTACH;FMTTYPE=text/plain;ENCODING=BASE64;VALUE=BINARY:aGVsbG8=\r\n"
    "DESCRIPTION:A line long enough that the program which wrote it folded it in two\r\n  places\\n and on\r\n"
    "BEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT5M\r\nEND:VALARM\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"))

(test "text that was not changed goes back byte for byte but for line ends"
  (fresh!)
  (calendar-test/server:event! server "work" "odd.ics" %odd)
  (sync!)
  (rename! "Odd one" "Even one")
  (sync!)
  (let ([there (calendar-test/server:text server "work" "odd.ics")]
        [wanted (let ([at (let loop ([i 0]) (if (string=? "SUMMARY:Odd one" (substring %odd i (+ i 15))) i (loop (+ i 1))))])
                  (string-append (substring %odd 0 at) "SUMMARY:Even one" (substring %odd (+ at 15) (string-length %odd))))])
    (check-equal? wanted there))
  (agree!))

(test "a change and a delete are each sent, the delete after looking at what is there"
  (with-sent! '(("Lunch" . 10) ("Review" . 11)))
  (rename! "Lunch" "Lunch with Ana")
  (delete! "Review")
  (sync!)
  (check-equal? '("Lunch with Ana") (server-titles))
  (check-equal? 1 (count-of "PUT"))
  (check-equal? 1 (count-of "DELETE"))
  (let ([at (let loop ([lines (log)] [i 0])
              (cond [(null? lines) #f] [(contains? (car lines) "DELETE ") i] [else (loop (cdr lines) (+ i 1))]))])
    (check (contains? (list-ref (log) (- at 1)) "GET ")))
  (agree!))

(test "an event made and deleted before it is sent never reaches the server"
  (fresh!)
  (make! "Never" 3 10 12)
  (delete! "Never")
  (sync!)
  (check-equal? 0 (writes))
  (check-equal? '() (server-titles))
  (agree!))

;; Two writers.

(test "changed in two places: changes to different fields are merged and said, and both have them"
  (with-sent! '(("Budget" . 10)))
  (server-change! "Budget" "LOCATION" "LOCATION:Room 4")
  (rename! "Budget" "Budget 2027")
  (sync!)
  (check (said? "Home: Merged changes to Budget 2027"))
  (check-equal? '("Budget 2027") (server-titles))
  (check (contains? (utf8->string (calendar/store:data (id "Budget 2027"))) "LOCATION:Room 4"))
  (agree!))

(define (conflicted!)
  (with-sent! '(("Budget" . 10)))
  (server-change! "Budget" "SUMMARY" "SUMMARY:Theirs")
  (server-change! "Theirs" "LOCATION" "LOCATION:Room 4")
  (rename! "Budget" "Mine")
  (edit! "Mine" "DESCRIPTION" "DESCRIPTION:my note")
  (clear!)
  (sync!))


(test "changed in two places: the same field is a conflict, nothing is sent and neither side is overwritten"
  (conflicted!)
  (check-equal? 0 (writes))
  (check-equal? '("Theirs") (server-titles))
  (check-equal? '("Mine") (titles))
  (check-equal? 'conflict (state "Mine"))
  (check-equal? (list (id "Mine")) (calendar/store:not-sent))
  (sync!)
  (check-equal? 0 (writes)))

(test "changed in two places: keep mine sends mine for that field, and both sides' other changes"
  (conflicted!)
  (calendar/store:keep-mine! (id "Mine"))
  (sync!)
  (check-equal? '("Mine") (server-titles))
  (check (contains? (data-of "Mine") "LOCATION:Room 4"))
  (check (contains? (data-of "Mine") "DESCRIPTION:my note"))
  (agree!))

(test "changed in two places: take the server's keeps the server's for that field, and my other changes are sent"
  (conflicted!)
  (calendar/store:keep-theirs! (id "Mine"))
  (sync!)
  (check-equal? '("Theirs") (server-titles))
  (check (contains? (data-of "Theirs") "DESCRIPTION:my note"))
  (check (contains? (data-of "Theirs") "LOCATION:Room 4"))
  (agree!))

(test "changed in two places: keep both makes a second event with nobody invited"
  (with-sent! '(("Budget" . 10)))
  (server-change! "Budget" "ATTENDEE" "ATTENDEE;CN=Ana:mailto:ana@x.example")
  (sync!)
  (server-change! "Budget" "SUMMARY" "SUMMARY:Theirs")
  (rename! "Budget" "Mine")
  (sync!)
  (clear!)
  (calendar/store:keep-both! (id "Mine"))
  (sync!)
  (check-equal? '("Mine" "Theirs") (server-titles))
  (check (not (contains? (data-of "Mine") "ATTENDEE")))
  (check (contains? (data-of "Theirs") "ATTENDEE"))
  (check-equal? 1 (count-of "PUT"))
  (agree!))

(test "deleted on the server, changed here: nothing is sent until answered, and keep my version sends it as new"
  (with-sent! '(("Budget" . 10)))
  (server-delete! "Budget")
  (rename! "Budget" "Mine")
  (sync!)
  (check (said? "Home: Mine was deleted on the server; what you changed is kept"))
  (check-equal? 0 (writes))
  (check-equal? 'conflict (state "Mine"))
  (calendar/store:keep-version! (id "Mine"))
  (sync!)
  (check-equal? '("Mine") (server-titles))
  (agree!))

(test "deleted on the server, changed here: let it go removes it here too"
  (with-sent! '(("Budget" . 10)))
  (server-delete! "Budget")
  (rename! "Budget" "Mine")
  (sync!)
  (calendar/store:let-go! (id "Mine"))
  (sync!)
  (check-equal? '() (titles))
  (check-equal? 0 (writes))
  (agree!))

(define (deleted-and-changed!)
  (with-sent! '(("Budget" . 10)))
  (delete! "Budget")
  (server-change! "Budget" "SUMMARY" "SUMMARY:Moved on")
  (sync!))

(test "deleted here, changed on the server: the delete is not sent, and the event is back and marked"
  (deleted-and-changed!)
  (check-equal? 0 (writes))
  (check (said? "Home: Budget was changed on the server, so it is not deleted"))
  (check-equal? '("Moved on") (titles))
  (check-equal? 'conflict (state "Moved on"))
  (check-equal? '("Moved on") (server-titles)))

(test "deleted here, changed on the server: delete all the same deletes it"
  (deleted-and-changed!)
  (calendar/store:delete-anyway! (id "Moved on"))
  (sync!)
  (check-equal? '() (server-titles))
  (check-equal? '() (titles))
  (agree!))

(test "deleted here, changed on the server: keep the server's brings it back"
  (deleted-and-changed!)
  (calendar/store:keep-servers! (id "Moved on"))
  (sync!)
  (check-equal? '("Moved on") (server-titles))
  (check-equal? #f (state "Moved on"))
  (agree!))

(test "deleted on both sides, it goes with nothing said"
  (with-sent! '(("Budget" . 10)))
  (delete! "Budget")
  (server-delete! "Budget")
  (sync!)
  (check-equal? '() (titles))
  (check-equal? '() (calendar/store:not-sent))
  (agree!))


(define (full next . arguments) (error 'push-test "the disk is full"))

(test "an answer that is no calendar, as a network's own page is, leaves the change waiting and sends the others"
  (with-sent! '(("Lunch" . 10) ("Review" . 11)))
  (rename! "Lunch" "Late lunch")
  (rename! "Review" "Late review")
  (mode! "at GET /dav/calendars/robin/work/Lunch" "page <html>sign in to the network</html>")
  (sync!)
  (check-equal? '("Late lunch" "Late review") (titles))
  (check (member "Late review" (server-titles)))
  (check (said? "is answered with no calendar text, so it is not sent yet"))
  (mode! "at GET /dav/calendars/robin/work/Lunch" "")
  (sync!)
  (check-equal? '("Late lunch" "Late review") (server-titles))
  (agree!))

(test "a write that cannot be recorded as on its way is not sent"
  (with-sent! '(("Lunch" . 10)))
  (rename! "Lunch" "Late lunch")
  (advice-add! calendar/store:%update-row! full)
  (clear!)
  (check-equal? 1 (length (test-runner:reports-during (lambda () (sync!)) 1)))
  (advice-remove! calendar/store:%update-row! full)
  (check-equal? 0 (writes))
  (check-equal? '("Late lunch") (titles))
  (sync!)
  (check-equal? '("Late lunch") (server-titles))
  (agree!))

(test "a new event whose send never arrived, deleted before it is sent again, leaves nothing on either side"
  (fresh!)
  (make! "Gone" 3 10 12)
  (mode! "cut" "PUT:down-before")
  (sync!)
  (mode! "cut" "")
  (calendar-test/server:up! server)
  (delete! "Gone")
  (sync!)
  (check-equal? '() (server-titles))
  (check-equal? '() (calendar-test/sides:rows))
  (agree!))

(test "undo of a delete the server has since changed brings back what was changed before it, with the server's change"
  (with-sent! '(("Lunch" . 10)))
  (rename! "Lunch" "Edited")
  (delete! "Edited")
  (server-change! "Lunch" "LOCATION" "LOCATION:Room 9")
  (sync!)
  (calendar/store:undo!)
  (check-equal? '("Edited") (titles))
  (check (contains? (data-of "Edited") "LOCATION:Room 9"))
  (sync!)
  (check-equal? '("Edited") (server-titles))
  (agree!))

(test "undo of a delete the server has since changed in the same field asks first"
  (with-sent! '(("Lunch" . 10)))
  (rename! "Lunch" "Mine")
  (delete! "Mine")
  (server-change! "Lunch" "SUMMARY" "SUMMARY:Theirs")
  (sync!)
  (check (guard (c [(calendar/store:changed-since? c) #t]) (calendar/store:undo!) #f))
  (calendar/store:undo-anyway!)
  (sync!)
  (check-equal? '("Mine") (server-titles))
  (agree!))
