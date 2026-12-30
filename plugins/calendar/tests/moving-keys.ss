#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar screen) (calendar event)
        (calendar-test events) (calendar-test page)
        (buffers) (document) (views) (layout) (timers) (echo-area) (command-picker) (completion) (minibuffer) (editing) (codicons) (sqlite)
        (only (datetime) make-plain-date plain-date->iso8601 zoned-date-time->plain-date zoned-date-time-hour
              zoned-date-time-minute))

(putenv "TZ" "Europe/London")

(define open! calendar-test/page:open!)
(define jump! calendar-test/page:jump!)
(define press! calendar-test/page:press!)
(define wait-until calendar-test/page:wait-until)
(define on calendar-test/page:on)
(define at-point calendar-test/page:at-point)
(define said calendar-test/page:said)
(define done calendar-test/page:line)
(define elements calendar-test/page:elements)
(define element-titled calendar-test/page:element-titled)
(define add! calendar-test/events:add!)
(define (at month d hour minute) (calendar-test/events:at month d hour minute))
(define (day month d) (calendar-test/events:day month d))

(add! "Standup" (at 3 10 9 0) (at 3 10 9 15))
(add! "Lunch with Ana" (at 3 10 12 30) (at 3 10 13 30))
(add! "Lisbon" (day 3 8) (day 3 10))
(add! "Friday walk" (at 3 12 16 0) (at 3 12 17 0))

(define (occurrence title)
  (find (lambda (o) (string=? title (calendar/store:occurrence-title o)))
    (calendar/store:events (day 3 1) (day 3 31))))

;; The day and start and end minutes of the event of TITLE, or its first and
;; last-but-one days.
(define (when-is title)
  (let* ([o (occurrence title)] [start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)]
         [clock (lambda (t) (+ (* 60 (zoned-date-time-hour t)) (zoned-date-time-minute t)))])
    (if (calendar/store:occurrence-all-day? o)
        (list (plain-date->iso8601 start) (plain-date->iso8601 end))
        (list (plain-date->iso8601 (zoned-date-time->plain-date start)) (clock start) (clock end)))))

(define (ghost-time)
  (let ([ghosts (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-event"))])
    (and (pair? ghosts)
         (test-user:element-text (car (test-user:elements (car ghosts) "calendar-event-time"))))))

(define (ghost-day)
  (let ([ghosts (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-event"))])
    (and (pair? ghosts) #t)))

(define (origins) (filter (lambda (e) (test-user:element-attribute e "data-origin")) (elements "calendar-event")))

;; The database has a change a moment before the command that made it has
;; kept its undo and said so.
(define (saved! message) (wait-until (lambda () (equal? message (done)))))

(define (moved! title when) (saved! (format "Moved ~a to ~a." title when)))

(define (go-to-lunch-of title)
  (jump! "10 mar 2027")
  (wait-until (lambda () (equal? "Standup" (on))))
  (press! "C-n")
  (wait-until (lambda () (equal? title (on)))))

(define (go-to-lunch!) (go-to-lunch-of "Lunch with Ana"))

(open!)

(test "move by key: M-down and M-up move a ghost a quarter hour, the old place marked, and RET saves once"
  (go-to-lunch!)
  (press! "M-<down>")
  (press! "M-<down>")
  (wait-until (lambda () (equal? "13:00–14:00" (ghost-time))))
  (check-equal? 1 (length (origins)))
  (check-equal? "Lunch with Ana: Wed 10 Mar, 13:00–14:00 · RET saves, C-g puts it back" (said))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
  (press! "M-<up>")
  (press! "RET")
  (moved! "Lunch with Ana" "Wed 10 Mar, 12:45")
  (check-equal? '("2027-03-10" 765 825) (when-is "Lunch with Ana"))
  (check-equal? #f (ghost-time))
  (check-equal? '() (origins))
  (check-equal? "Lunch with Ana" (on))
  (check-equal? "Moved Lunch with Ana to Wed 10 Mar, 12:45." (test-user:element-text (car (elements "calendar-notice-said"))))
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))))
  ;; One save, so the next undo takes back what came before it.
  (press! "C-/")
  (wait-until (lambda () (not (occurrence "Friday walk"))))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
  (add! "Friday walk" (at 3 12 16 0) (at 3 12 17 0)))

(test "move by key: M-left and M-right move it a day, over the week's edge too"
  (go-to-lunch!)
  (press! "M-<right>")
  (press! "M-<right>")
  (press! "M-<right>")
  (press! "M-<right>")
  (press! "M-<right>")
  (wait-until (lambda () (equal? "15 – 21 March 2027, week 11" (calendar-test/page:title))))
  (check-equal? "12:30–13:30" (ghost-time))
  (press! "RET")
  (moved! "Lunch with Ana" "Mon 15 Mar, 12:30")
  (check-equal? '("2027-03-15" 750 810) (when-is "Lunch with Ana"))
  (check-equal? "Lunch with Ana" (on))
  (press! "M-<left>")
  (press! "RET")
  (moved! "Lunch with Ana" "Sun 14 Mar, 12:30")
  (check-equal? '("2027-03-14" 750 810) (when-is "Lunch with Ana"))
  (press! "C-/")
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "move by key: C-g puts it back, and so does ESC"
  (go-to-lunch!)
  (for-each
    (lambda (quit)
      (press! "M-<down>")
      (wait-until (lambda () (ghost-time)))
      (press! quit)
      (wait-until (lambda () (not (ghost-time))))
      (check-equal? '() (origins))
      (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
      (check-equal? "Lunch with Ana" (on)))
    '("C-g" "ESC"))
  (test-user:press! "n")
  (test-user:settle)
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))

(test "move by key: C-g after turning the page comes back to the event"
  (go-to-lunch!)
  (do ([i 0 (+ i 1)]) ((= i 7)) (press! "M-<right>"))
  (wait-until (lambda () (equal? "15 – 21 March 2027, week 11" (calendar-test/page:title))))
  (press! "C-g")
  (wait-until (lambda () (equal? "Lunch with Ana" (on))))
  (check-equal? "8 – 14 March 2027, week 10" (calendar-test/page:title)))

(test "move by key: moving point to another event saves once"
  (go-to-lunch!)
  (press! "M-<down>")
  (press! "n")
  ;; The save says its words once it has gone to the event it moved.
  (moved! "Lunch with Ana" "Wed 10 Mar, 12:45")
  (check-equal? '("2027-03-10" 765 825) (when-is "Lunch with Ana"))
  (check-equal? "Friday walk" (on))
  (check-equal? #f (ghost-time))
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "stretch by key: S-down and S-up move the end a quarter hour, never below 15 minutes"
  (go-to-lunch!)
  (press! "S-<down>")
  (wait-until (lambda () (equal? "12:30–13:45" (ghost-time))))
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-10" 750 825) (when-is "Lunch with Ana"))))
  (saved! "Lunch with Ana now ends 13:45.")
  (do ([i 0 (+ i 1)]) ((= i 8)) (press! "S-<up>"))
  (wait-until (lambda () (equal? "12:30–12:45" (ghost-time))))
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-10" 750 765) (when-is "Lunch with Ana"))))
  (press! "C-/")
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "move by key: an end moved and then the start moved are saved together"
  (go-to-lunch!)
  (press! "S-<down>")
  (press! "M-<down>")
  (wait-until (lambda () (equal? "12:45–14:00" (ghost-time))))
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-10" 765 840) (when-is "Lunch with Ana"))))
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "move by key: a key that moves nothing saves nothing"
  (go-to-lunch!)
  (press! "M-<down>")
  (press! "M-<up>")
  (press! "RET")
  (test-user:settle)
  (check-equal? #f (ghost-time))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))

(test "move by key: an event of whole days moves by days, and says so to the other keys"
  (jump! "8 mar 2027")
  (wait-until (lambda () (equal? "Lisbon" (on))))
  (press! "M-<down>")
  (wait-until (lambda () (equal? "An event of whole days moves by days" (said))))
  (press! "M-<right>")
  (wait-until (lambda () (pair? (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-bar")))))
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-09" "2027-03-11") (when-is "Lisbon"))))
  (saved! "Moved Lisbon to Tue 9 Mar – Wed 10 Mar.")
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-08" "2027-03-10") (when-is "Lisbon")))))

(test "move by key: a read-only calendar says so and nothing moves"
  (go-to-lunch!)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db "update calendar set writable = 0")
    (press! "g")
    (test-user:settle)
    (go-to-lunch!)
    (press! "M-<down>")
    (wait-until (lambda () (equal? "On this computer is read-only" (said))))
    (check-equal? #f (ghost-time))
    (sqlite-execute db "update calendar set writable = 1")
    (sqlite-close db)
    (press! "g")
    (test-user:settle)))

(define (menu) (apply string-append (map test-user:element-text (elements "transient-title"))))

(define (days-of title)
  (map (lambda (o) (plain-date->iso8601 (zoned-date-time->plain-date (calendar/store:occurrence-start o))))
    (filter (lambda (o) (string=? title (calendar/store:occurrence-title o))) (calendar/store:events (day 3 1) (day 4 1)))))

(test "move by key: a repeating event asks which events once, and o moves that one alone"
  (let ([data (utf8->string (calendar-test/events:data "Weekly" (at 3 11 17 0) (at 3 11 18 0)))])
    (calendar/store:add! 1
      (string->utf8
        (let loop ([i 0])
          (if (string=? "END:VEVENT" (substring data i (+ i 10)))
              (string-append (substring data 0 i) "RRULE:FREQ=WEEKLY;COUNT=3\n" (substring data i (string-length data)))
              (loop (+ i 1)))))))
  (jump! "11 mar 2027")
  (wait-until (lambda () (equal? "Weekly" (on))))
  (press! "M-<down>")
  (press! "M-<down>")
  (check-equal? '("2027-03-11" "2027-03-18" "2027-03-25") (days-of "Weekly"))
  (press! "RET")
  (wait-until (lambda () (equal? "Move a repeating event: Weekly, every week, 3 times" (menu))))
  (press! "o")
  (wait-until (lambda () (equal? "Moved Weekly to Thu 11 Mar, 17:30." (done))))
  (check-equal? '(("17:30" "17:00" "17:00"))
    (list (map (lambda (o) (format "~a:~a" (zoned-date-time-hour (calendar/store:occurrence-start o))
                              (let ([m (zoned-date-time-minute (calendar/store:occurrence-start o))]) (if (= m 0) "00" m))))
            (filter (lambda (o) (string=? "Weekly" (calendar/store:occurrence-title o))) (calendar/store:events (day 3 1) (day 4 1))))))
  (press! "C-/")
  (wait-until (lambda () (equal? "Changed Weekly back" (said)))))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db)))

(define (question)
  (apply string-append (map test-user:element-text (elements "minibuffer-question"))))

(test "move by key: another field changed meanwhile is kept beside the new time"
  (go-to-lunch!)
  (press! "M-<down>")
  (wait-until (lambda () (ghost-time)))
  (sql! "update resource set data = cast(replace(cast(data as text), 'SUMMARY:Lunch with Ana', 'SUMMARY:Lunch with Ben') as blob), revision = revision + 1")
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-10" 765 825) (when-is "Lunch with Ben"))))
  (test-user:settle)
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben")))))

(test "move by key: a time changed meanwhile asks first, and n leaves it"
  (go-to-lunch-of "Lunch with Ben")
  (press! "M-<down>")
  (wait-until (lambda () (ghost-time)))
  (sql! "update resource set data = cast(replace(cast(data as text), 'T123000', 'T124500') as blob), revision = revision + 1")
  (press! "RET")
  (wait-until (lambda () (equal? "Lunch with Ben changed since. Make your change anyway? (y or n) " (question))))
  (press! "n")
  (wait-until (lambda () (not (ghost-time))))
  (check-equal? '("2027-03-10" 765 810) (when-is "Lunch with Ben"))
  (sql! "update resource set data = cast(replace(cast(data as text), 'T124500', 'T123000') as blob), revision = revision + 1")
  (press! "g")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben")))))

(define (line) (map test-user:element-text (elements "calendar-notice-said")))

(test "the line said of a change goes by itself after ten seconds, and C-/ still takes the change back"
  (go-to-lunch-of "Lunch with Ben")
  (timers:hold-clock!)
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (equal? '("Moved Lunch with Ben to Wed 10 Mar, 12:45.") (line))))
  (timers:advance! 9)
  (test-user:settle)
  (check-equal? 1 (length (line)))
  (timers:advance! 2)
  (wait-until (lambda () (null? (line))))
  (timers:release-clock!)
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben")))))

(test "the line said of a change goes with a change of view or of date"
  (for-each
    (lambda (leave back)
      (go-to-lunch-of "Lunch with Ben")
      (press! "M-<down>")
      (press! "RET")
      (wait-until (lambda () (pair? (line))))
      (leave)
      (wait-until (lambda () (null? (line))))
      (back)
      (press! "C-/")
      (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben")))))
    (list (lambda () (press! "d")) (lambda () (press! "f")) (lambda () (press! ".")))
    (list (lambda () (press! "w")) (lambda () (press! "b")) (lambda () (void)))))

(test "move by key: earlier, across the time the clocks skip, moves earlier"
  (add! "Early" (at 3 28 2 0) (at 3 28 3 0))
  (jump! "28 mar 2027")
  (wait-until (lambda () (equal? "Early" (on))))
  (press! "M-<up>")
  (press! "RET")
  (moved! "Early" "Sun 28 Mar, 0:45")
  (check-equal? '("2027-03-28" 45 165) (when-is "Early"))
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-28" 120 180) (when-is "Early")))))

(test "move by key: a zone that changes while an event is being moved drops the move"
  (go-to-lunch-of "Lunch with Ben")
  (press! "M-<down>")
  (wait-until (lambda () (ghost-time)))
  (putenv "TZ" "America/New_York")
  (press! "RET")
  (wait-until (lambda () (equal? "The time zone changed; nothing was moved" (said))))
  (check-equal? #f (ghost-time))
  (putenv "TZ" "Europe/London")
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben")))
