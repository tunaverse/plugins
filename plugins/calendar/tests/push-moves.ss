#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar accounts) (calendar sync) (calendar event)
        (calendar words) (calendar-test server) (calendar-test account) (calendar-test sides) (processes) (sqlite)
        (only (datetime) make-plain-date make-plain-date-time plain-date-time->zoned-date-time time-zone current-instant))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(calendar-test/sides:start!)

(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define server (calendar-test/sides:server))
(define sync! calendar-test/sides:sync!)
(define mode! calendar-test/sides:mode!)
(define log calendar-test/sides:log)
(define clear! calendar-test/sides:clear!)

(define (calendar-named name)
  (find (lambda (c) (string=? name (calendar/store:calendar-name c))) (calendar/store:calendars)))
(define (calendar-id name) (calendar/store:calendar-id (calendar-named name)))

;; Three calendars that take changes, and the one that takes none.
(define (fresh!)
  (for-each calendar/accounts:remove! (calendar/store:synced-accounts))
  (calendar-test/server:up! server)
  (calendar-test/account:two-calendars! server)
  (calendar-test/server:calendar! server "home" "name=Home")
  (calendar-test/server:calendar! server "gym" "name=Gym")
  (calendar-test/account:add! server)
  (sync!)
  (clear!))

(define (event-data name . lines)
  (apply string-append "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Other//EN\r\nBEGIN:VEVENT\r\nUID:" name "@x.example\r\n"
    (append (map (lambda (l) (string-append l "\r\n")) lines) '("END:VEVENT\r\nEND:VCALENDAR\r\n"))))

(define (series! title)
  (calendar-test/server:event! server "work" (string-append title ".ics")
    (event-data title (string-append "SUMMARY:" title) "DTSTAMP:20270101T000000Z" "DTSTART:20270301T090000Z" "DTEND:20270301T100000Z"
      "RRULE:FREQ=WEEKLY;COUNT=6"))
  (sync!)
  (clear!))

(define (occurrences)
  (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1)))

(define (of title)
  (filter (lambda (o) (string=? title (calendar/store:occurrence-title o))) (occurrences)))

(define (id title) (car (calendar/store:occurrence-ref (car (of title)))))
(define (data title) (calendar/store:data (id title)))
(define (in title) (map (lambda (o) (calendar/store:calendar-name (calendar/store:occurrence-calendar o))) (of title)))

(define (on-server key) (calendar-test/server:names server key))
(define (server-holds key title)
  (length (filter (lambda (n)
                    (let ([text (calendar-test/server:text server key n)])
                      (string-contains text (string-append "SUMMARY:" title))))
            (on-server key))))

(define (string-contains text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (writes)
  (filter (lambda (line) (or (string-contains line "PUT ") (string-contains line "DELETE "))) (log)))

;; The method and the calendar of each write, in order.
(define (written)
  (map (lambda (line)
         (let* ([method (substring line 0 (let loop ([i 0]) (if (char=? (string-ref line i) #\space) i (loop (+ i 1)))))]
                [calendar (find (lambda (key) (string-contains line (string-append "/" key "/"))) '("work" "home" "gym"))])
           (list method calendar)))
    (writes)))

(define (move! title calendar)
  (calendar/store:move! (id title) (data title) (calendar-id calendar) (data title)))

(define stamp (current-instant))

;; The series of TITLE split at its third instance, and the later half renamed.
(define (split! title later)
  (let*-values ([(calendars) (calendar/event:parse (data title))]
                [(instance) (cdr (calendar/store:occurrence-ref (list-ref (of title) 2)))]
                [(before after) (calendar/event:split calendars instance (calendar/event:new-uid) stamp '())]
                [(after) (calendar/event:edit after instance 'all (calendar/event:make-change later #f #f #f #f #f #f) stamp '())])
    (calendar/store:split! (id title) (data title) (calendar/event:text before) (calendar/event:text after))))

(define (refused-message thunk)
  (guard (c [(not (warning-only? c))
             (if (format-condition? c) (apply format (condition-message c) (condition-irritants c)) (condition-message c))])
    (thunk)
    #f))

(test "this and later ones, changed offline, are sent: the later half first, then the earlier shortened"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (check-equal? '(2 4) (list (length (of "Standup")) (length (of "Standup later"))))
  (check-equal? '("Waiting to be moved; try again when it has been sent"
                  "Waiting to be moved; try again when it has been sent")
    (list (refused-message (lambda () (calendar/store:change! (id "Standup") (data "Standup") (string->utf8 "x"))))
      (refused-message (lambda () (calendar/store:remove! (id "Standup") (data "Standup"))))))
  (check-equal? '() (writes))
  (sync!)
  (check-equal? '(("PUT" "work") ("PUT" "work")) (written))
  (check-equal? '(1 1 2) (list (server-holds "work" "Standup later") (- (server-holds "work" "Standup") 1) (length (on-server "work"))))
  (check-equal? '(2 4) (list (length (of "Standup")) (length (of "Standup later"))))
  (check-equal? 0 (calendar/store:waiting))
  (check-equal? #f (calendar/store:waits-for (id "Standup"))))

(test "a later half the server refuses keeps the earlier one as it was there, until it is put back"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (mode! "at PUT /work/" "status 403")
  (sync!)
  (check-equal? 1 (length (writes)))
  (check-equal? 1 (length (on-server "work")))
  (mode! "at PUT /work/" "")
  (calendar/store:put-back! (car (calendar/store:not-sent)))
  (check-equal? 6 (length (of "Standup")))
  (check-equal? '() (of "Standup later"))
  (clear!)
  (sync!)
  (check-equal? '() (writes))
  (check-equal? 0 (calendar/store:waiting)))

(test "deleting the later half leaves the earlier one shortened, and sends it"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (calendar/store:remove! (id "Standup later") (data "Standup later"))
  (check-equal? #f (calendar/store:waits-for (id "Standup")))
  (sync!)
  (check-equal? '(("PUT" "work")) (written))
  (check-equal? 2 (length (of "Standup")))
  (check-equal? 1 (length (on-server "work"))))

(test "undoing a split before it is sent makes the series whole and sends nothing"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (calendar/store:undo!)
  (check-equal? 6 (length (of "Standup")))
  (check-equal? '() (of "Standup later"))
  (sync!)
  (check-equal? '() (writes)))

(test "undoing a split after it is sent puts the series back before the later half goes"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (sync!)
  (clear!)
  (calendar/store:undo!)
  (check-equal? 6 (length (of "Standup")))
  (sync!)
  (check-equal? '(("PUT" "work") ("DELETE" "work")) (written))
  (check-equal? 1 (length (on-server "work"))))

(test "a change on the server to a series whose earlier half waits is asked about: keep my split"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (calendar-test/sides:server-change! "Standup" "LOCATION" "LOCATION:hall")
  (sync!)
  (check-equal? 1 (length (calendar/store:not-sent)))
  (calendar/store:keep-mine! (car (calendar/store:not-sent)))
  (sync!)
  (check-equal? '() (calendar/store:not-sent))
  (check-equal? '(2 4) (list (length (of "Standup")) (length (of "Standup later")))))

(test "a change on the server to a series whose earlier half waits is asked about: take the server's, the later half goes"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  (calendar-test/sides:server-change! "Standup" "LOCATION" "LOCATION:hall")
  (sync!)
  (calendar/store:keep-theirs! (car (calendar/store:not-sent)))
  (sync!)
  (check-equal? 6 (length (of "Standup")))
  (check-equal? '() (of "Standup later"))
  (check-equal? 1 (length (on-server "work")))
  (check-equal? 1 (server-holds "work" "Standup")))

(test "a later half deleted on the server once it arrived leaves the earlier one shortened"
  (fresh!)
  (series! "Standup")
  (split! "Standup" "Standup later")
  ;; The later half arrives, and the earlier one's write does not.
  (mode! "at PUT /work/Standup.ics" "status 503")
  (sync!)
  (mode! "at PUT /work/Standup.ics" "")
  (for-each (lambda (name)
              (when (string-contains (calendar-test/server:text server "work" name) "SUMMARY:Standup later")
                (calendar-test/server:gone! server "work" name)))
    (on-server "work"))
  (sync!)
  (sync!)
  (check-equal? 2 (length (of "Standup")))
  (check-equal? '() (of "Standup later"))
  (check-equal? 1 (server-holds "work" "Standup")))

(test "an event with a question waiting is not moved or split, and the server's version stays"
  (fresh!)
  (series! "Standup")
  (calendar-test/server:event! server "work" "Standup.ics"
    (event-data "Standup" "SUMMARY:Theirs" "DTSTAMP:20270101T000000Z" "DTSTART:20270301T090000Z" "DTEND:20270301T100000Z"
      "RRULE:FREQ=WEEKLY;COUNT=6"))
  (calendar/store:change! (id "Standup") (data "Standup")
    (string->utf8 (event-data "Standup" "SUMMARY:Mine" "DTSTAMP:20270101T000000Z" "DTSTART:20270301T090000Z" "DTEND:20270301T100000Z"
                    "RRULE:FREQ=WEEKLY;COUNT=6")))
  (sync!)
  (check-equal? "Mine was changed here and on the server; open it and choose first"
    (refused-message (lambda () (move! "Mine" "Home"))))
  (check-equal? "Mine was changed here and on the server; open it and choose first"
    (refused-message (lambda () (split! "Mine" "Mine later"))))
  (check-equal? 1 (server-holds "work" "Theirs")))

(define (event! title)
  (calendar-test/account:put! server "work" (string-append title ".ics") title "0310")
  (sync!)
  (clear!))

(test "another calendar: the event is made there, then deleted here"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (check-equal? '("Home") (in "Lunch"))
  (check-equal? '() (writes))
  (sync!)
  (check-equal? '(("PUT" "home") ("DELETE" "work")) (written))
  (check-equal? '(1 0) (list (server-holds "home" "Lunch") (server-holds "work" "Lunch")))
  (check-equal? 0 (calendar/store:waiting)))

(test "a move refused by the other calendar leaves it where it was, and put back says so"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (mode! "at PUT /home/" "status 403")
  (sync!)
  (check-equal? 1 (length (writes)))
  (check-equal? 1 (server-holds "work" "Lunch"))
  (mode! "at PUT /home/" "")
  (calendar/store:put-back! (car (calendar/store:not-sent)))
  (check-equal? '("Work") (in "Lunch"))
  (clear!)
  (sync!)
  (check-equal? '() (writes))
  (check-equal? 1 (server-holds "work" "Lunch")))

(test "undo of a move before it is sent sends nothing"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (calendar/store:undo!)
  (check-equal? '("Work") (in "Lunch"))
  (sync!)
  (check-equal? '() (writes))
  (check-equal? 0 (calendar/store:waiting)))

(test "undo of a move after it is sent puts it back before the copy is deleted"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (sync!)
  (clear!)
  (calendar/store:undo!)
  (check-equal? '("Work") (in "Lunch"))
  (sync!)
  (check-equal? '(("PUT" "work") ("DELETE" "home")) (written))
  (check-equal? '(1 0) (list (server-holds "work" "Lunch") (server-holds "home" "Lunch"))))

(test "deleting a moved event deletes it where it was, and sends nothing of the new one"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (calendar/store:remove! (id "Lunch") (data "Lunch"))
  (sync!)
  (check-equal? '(("DELETE" "work")) (written))
  (check-equal? '(0 0) (list (server-holds "work" "Lunch") (server-holds "home" "Lunch"))))

(test "moving it on again before it is sent waits for the newer one"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (move! "Lunch" "Gym")
  (check-equal? '("Gym") (in "Lunch"))
  (sync!)
  (check-equal? '(("PUT" "gym") ("DELETE" "work")) (written))
  (check-equal? '(1 0 0) (list (server-holds "gym" "Lunch") (server-holds "home" "Lunch") (server-holds "work" "Lunch"))))

(test "moving it on again and then refused puts it back where the server has it"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (move! "Lunch" "Gym")
  (mode! "at PUT /gym/" "status 403")
  (sync!)
  (mode! "at PUT /gym/" "")
  (calendar/store:put-back! (car (calendar/store:not-sent)))
  (check-equal? '("Work") (in "Lunch"))
  (clear!)
  (sync!)
  (check-equal? '() (writes))
  (check-equal? 1 (server-holds "work" "Lunch")))

(test "moving it back before it is sent sends nothing"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (move! "Lunch" "Work")
  (check-equal? '("Work") (in "Lunch"))
  (sync!)
  (check-equal? '() (writes))
  (check-equal? 0 (calendar/store:waiting)))

(test "moving it on after the copy arrived keeps one where it is moved to"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  ;; The copy arrives, and the network goes before the delete.
  (mode! "cut" "DELETE:down-before")
  (sync!)
  (calendar-test/server:up! server)
  (move! "Lunch" "Gym")
  (clear!)
  (sync!)
  (check-equal? '("Gym") (in "Lunch"))
  (check-equal? '(1 0 0) (list (server-holds "gym" "Lunch") (server-holds "home" "Lunch") (server-holds "work" "Lunch"))))

(test "a calendar gone on the server while an event waits to move into it keeps it where it was"
  (fresh!)
  (event! "Lunch")
  (move! "Lunch" "Home")
  (calendar-test/server:calendar! server "home" "gone=1")
  (sync!)
  (check-equal? '(1) (list (server-holds "work" "Lunch")))
  (check-equal? '("Work") (in "Lunch"))
  (check (calendar-test/sides:said? "Lunch was not moved, since the calendar it was moving to is gone")))

(test "a move of an event made here and never sent sends it once, where it was moved to"
  (fresh!)
  (calendar/store:add! (calendar-id "Work")
    (calendar/event:text (calendar/event:new "n@x.example" stamp "New" ""
                           (plain-date-time->zoned-date-time (make-plain-date-time 2027 3 10 9 0) (time-zone "Europe/London"))
                           (plain-date-time->zoned-date-time (make-plain-date-time 2027 3 10 10 0) (time-zone "Europe/London")))))
  (move! "New" "Home")
  (sync!)
  (check-equal? '(("PUT" "home")) (written))
  (check-equal? 0 (calendar/store:waiting)))

(test "removing the account an event was moved into keeps it where it was"
  (fresh!)
  (let ([other (calendar-test/server:start!)])
    (calendar-test/server:reset! other)
    (calendar-test/server:calendar! other "cafe" "name=Cafe")
    (calendar-test/account:add! other)
    (sync!)
    (event! "Lunch")
    (move! "Lunch" "Cafe")
    (check-equal? '("Cafe") (in "Lunch"))
    (calendar/accounts:remove!
      (find (lambda (a) (string=? (calendar/store:account-url a) (calendar-test/server:url other "/"))) (calendar/store:synced-accounts)))
    (check-equal? '("Work") (in "Lunch"))
    (clear!)
    (sync!)
    (check-equal? '() (writes))
    (check-equal? 1 (server-holds "work" "Lunch"))
    (calendar-test/server:stop! other)))

(test "a move across accounts is made in the new one, then deleted from the old"
  (fresh!)
  (let ([other (calendar-test/server:start!)])
    (calendar-test/server:reset! other)
    (calendar-test/server:calendar! other "cafe" "name=Cafe")
    (calendar-test/account:add! other)
    (sync!)
    (event! "Lunch")
    (move! "Lunch" "Cafe")
    ;; The delete from the first account waits for the second's run, after
    ;; which a change is sent a moment later.
    (sync!)
    (sync!)
    (check-equal? '(("DELETE" "work")) (written))
    (check-equal? 1 (length (calendar-test/server:names other "cafe")))
    (check-equal? 0 (server-holds "work" "Lunch"))
    (calendar-test/server:stop! other)))
