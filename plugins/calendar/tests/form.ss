#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar screen) (calendar event)
        (calendar-test events) (calendar-test page)
        (buffers) (document) (views) (layout) (command-picker) (completion) (minibuffer) (editing) (sqlite)
        (only (datetime) current-instant make-plain-date plain-date->iso8601 zoned-date-time->plain-date zoned-date-time-hour
              zoned-date-time-minute))

(putenv "TZ" "Europe/London")

(define open! calendar-test/page:open!)
(define jump! calendar-test/page:jump!)
(define press! calendar-test/page:press!)
(define type! calendar-test/page:type!)
(define wait-until calendar-test/page:wait-until)
(define on calendar-test/page:on)
(define at-point calendar-test/page:at-point)
(define said calendar-test/page:said)
(define done calendar-test/page:line)
(define elements calendar-test/page:elements)
(define add! calendar-test/events:add!)
(define click! calendar-test/page:click!)
(define button calendar-test/page:button)
(define (at month d hour minute) (calendar-test/events:at month d hour minute))
(define (day month d) (calendar-test/events:day month d))

(define (buffer-name)
  (let ([b (views:buffer (layout:selected-view))]) (and b (buffers:name b))))

(define (texts class) (map test-user:element-text (elements class)))

(define (echoes) (texts "calendar-echo-text"))

(define (echo-of part)
  (find (lambda (text) (string-contains text part)) (echoes)))

(define (string-contains text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (body)
  (let ([doc (buffers:document (views:buffer (layout:selected-view)))])
    (document:text doc 1 (- (document:length doc) 1))))

;; The position in the form of the value of the field NAME.
(define (value-position name)
  (let ([text (body)] [label (string-append name ":")])
    (let loop ([i 0])
      (if (string=? label (substring text i (+ i (string-length label))))
          (+ 1 i 10)
          (loop (+ i 1))))))

(define (field! name value)
  "Puts point on the value of NAME, kills it and types VALUE."
  (views:set-point! (layout:selected-view) (value-position name))
  (press! "C-k")
  (type! value)
  (test-user:settle))

(define (field name)
  (let* ([text (body)] [from (- (value-position name) 1)])
    (let loop ([end from])
      (if (or (= end (string-length text)) (char=? #\newline (string-ref text end)))
          (substring text from end)
          (loop (+ end 1))))))

(define (all title)
  (filter (lambda (o) (string=? title (calendar/store:occurrence-title o)))
    (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1))))

(define (clock t) (+ (* 60 (zoned-date-time-hour t)) (zoned-date-time-minute t)))

;; Each instance of TITLE as its date, start and end minutes, or its first and
;; after-last dates.
(define (whens title)
  (map (lambda (o)
         (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)])
           (if (calendar/store:occurrence-all-day? o)
               (list (plain-date->iso8601 start) (plain-date->iso8601 end))
               (list (plain-date->iso8601 (zoned-date-time->plain-date start)) (clock start) (clock end)))))
    (all title)))

(define (id title) (car (calendar/store:occurrence-ref (car (all title)))))
(define (data title) (utf8->string (calendar/store:data (id title))))

(define (lines-starting title prefix)
  (filter (lambda (line) (and (>= (string-length line) (string-length prefix)) (string=? prefix (substring line 0 (string-length prefix)))))
    (let loop ([chars (string->list (data title))] [line '()] [out '()])
      (cond
        [(null? chars) (reverse out)]
        [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) out))]
        [else (loop (cdr chars) (cons (car chars) line) out)]))))

(define (%date-of iso)
  (make-plain-date (string->number (substring iso 0 4)) (string->number (substring iso 5 7)) (string->number (substring iso 8 10))))

;; Shows the calendar with point on the event of TITLE on the date ISO, again
;; until a draw still on its way has not moved point from it.
(define (go-to! title iso)
  (unless (equal? "*calendar*" (buffer-name))
    (layout:switch-to-buffer (calendar/screen:buffer)))
  (let* ([date (%date-of iso)]
         [o (find (lambda (o) (and (string=? title (calendar/store:occurrence-title o)) (equal? date (calendar/store:start-date o))))
              (calendar/store:events date (%date-of "2027-12-31")))]
         [ref (calendar/store:occurrence-ref o)])
    (wait-until (lambda ()
                  (or (and (equal? (car ref) (at-point 'id)) (equal? (cdr ref) (at-point 'instance)))
                      (begin (calendar/screen:point-on! (layout:selected-view) ref date) #f))))))

(define (save!)
  (press! "C-c C-c"))

(define (menu) (apply string-append (texts "transient-title")))

(define (entries) (apply string-append (texts "transient-entry")))

(define (prompt-said) (apply string-append (map test-user:element-text (elements "minibuffer-message"))))

(define (question) (apply string-append (map test-user:element-text (elements "minibuffer-question"))))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db)))

(add! "Dentist" (at 3 9 16 0) (at 3 9 17 0))
(open!)
(jump! "10 mar 2027")

(test "new by form: C-u c opens a form, one line a field, with what each was read as under it"
  (press! "C-u c")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (check-equal? "wed 10 mar 2027 all day" (field "When"))
  (check-equal? "On this computer" (field "Calendar"))
  (check-equal? "never" (field "Repeat"))
  (type! "Planning")
  (field! "When" "9:30-10")
  (check-equal? "Wednesday 10 March 2027, 9:30 to 10:00, 30 min" (echo-of "March"))
  (field! "Where" "Room 2")
  (views:set-point! (layout:selected-view) (string-length (body)))
  (type! "Bring the plan")
  (save!)
  (wait-until (lambda () (= 1 (length (all "Planning")))))
  (check-equal? '(("2027-03-10" 570 600)) (whens "Planning"))
  (check-equal? '("LOCATION:Room 2") (lines-starting "Planning" "LOCATION"))
  (check-equal? '("DESCRIPTION:Bring the plan") (lines-starting "Planning" "DESCRIPTION"))
  (wait-until (lambda () (equal? "Added Planning" (done)))))

(test "new by form: the grid shows where it lands while it is typed, and C-c C-k throws it away"
  (jump! "10 mar 2027")
  (press! "C-u c")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (type! "Ghost")
  (field! "When" "15:00")
  (wait-until (lambda () (pair? (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-event")))))
  (press! "C-c C-k")
  (wait-until (lambda () (equal? "Threw the form away" (said))))
  (check-equal? '() (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-event")))
  (check-equal? '() (all "Ghost")))

(test "new by form: a field it cannot read is marked on its line and said, and nothing is saved"
  (press! "C-u c")
  (type! "Broken")
  (field! "When" "blorp")
  (check (echo-of "Not a time: blorp"))
  (field! "Repeat" "every blue moon")
  (check (echo-of "Not a repeat: every blue moon"))
  (save!)
  (wait-until (lambda () (equal? "Not a time: blorp" (said))))
  (field! "When" "9:00")
  (save!)
  (wait-until (lambda () (equal? "Not a repeat: every blue moon" (said))))
  (check-equal? '() (all "Broken"))
  (press! "C-c C-k"))

(test "new by form: nothing typed goes before the first field's name, and typing at a value's start does"
  (press! "C-u c")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (let ([buffer (views:buffer (layout:selected-view))])
    (check (buffers:refuses-text? buffer 1 1))
    (check (not (buffers:refuses-text? buffer (value-position "Title") (value-position "Title")))))
  (press! "C-c C-k"))

(test "new by one line, with all fields: C-o opens the form with what was read"
  (go-to! "Planning" "2027-03-10")
  (press! "c")
  (type! "lunch with Bo 12 mar 1pm at Cafe")
  (press! "C-o")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (check-equal? "lunch with Bo" (field "Title"))
  (check-equal? "fri 12 mar 2027 13:00-14:00" (field "When"))
  (check-equal? "Cafe" (field "Where"))
  (save!)
  (wait-until (lambda () (= 1 (length (all "lunch with Bo"))))))

(test "make one repeat: every tue in one line, and every 2 weeks on wed until a date in the form"
  (go-to! "Planning" "2027-03-10")
  (press! "c")
  (type! "gym every tue 7am until 30 mar")
  (press! "RET")
  (wait-until (lambda () (= 3 (length (all "gym")))))
  (check-equal? '(("2027-03-16" 420 480) ("2027-03-23" 420 480) ("2027-03-30" 420 480))
    (whens "gym"))
  (go-to! "Planning" "2027-03-10")
  (press! "C-u c")
  (type! "Club")
  (field! "When" "wed 10 mar 2027 19:00")
  (field! "Repeat" "every 2 weeks on wed until 30 jun 2027")
  (check (echo-of "every 2 weeks on Wednesday until 30 June"))
  (save!)
  (wait-until (lambda () (= 9 (length (all "Club")))))
  (check (pair? (lines-starting "Club" "RRULE:FREQ=WEEKLY;UNTIL=20270630T"))))

(test "change one that repeats: saving asks once, o only this one, and q leaves it as it was"
  (go-to! "gym" "2027-03-23")
  (press! "e")
  (wait-until (lambda () (equal? "*edit gym*" (buffer-name))))
  (check-equal? "tue 23 mar 2027 7:00-8:00" (field "When"))
  (check-equal? "every week on tue until 30 mar 2027" (field "Repeat"))
  (field! "Where" "Hall")
  (save!)
  (wait-until (lambda () (string-contains (menu) "Change a repeating event: gym, every week on Tuesday until 30 March 2027")))
  (check (string-contains (entries) "only this one, Tue 23 Mar"))
  (check (string-contains (entries) "this and later ones"))
  (check (string-contains (entries) "all of them"))
  (press! "q")
  (wait-until (lambda () (null? (elements "transient-title"))))
  (test-user:settle)
  (check-equal? '() (lines-starting "gym" "LOCATION"))
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "ESC")
  (wait-until (lambda () (null? (elements "transient-title"))))
  (check-equal? '() (lines-starting "gym" "LOCATION"))
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "o")
  (wait-until (lambda () (equal? "Saved gym" (done))))
  (check-equal? 1 (length (lines-starting "gym" "LOCATION:Hall")))
  (check-equal? '("" "Hall" "") (map calendar/store:occurrence-place (all "gym"))))

(test "one changed alone keeps its own values through later changes to all, and its page says it is changed"
  (go-to! "gym" "2027-03-16")
  (press! "e")
  (field! "Title" "swim")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "a")
  (wait-until (lambda () (equal? "Saved swim" (done))))
  (check-equal? 3 (length (all "swim")))
  (check-equal? '("" "Hall" "") (map calendar/store:occurrence-place (all "swim")))
  (go-to! "swim" "2027-03-23")
  (press! "o")
  (wait-until (lambda () (member "Changed from the series" (texts "calendar-muted"))))
  (press! "q"))

(test "see the series: its page says every week on Tuesday until 30 March, and the next dates"
  (go-to! "swim" "2027-03-16")
  (wait-until (lambda () (equal? "swim" (on))))
  (press! "o")
  (wait-until (lambda () (member "every week on Tuesday until 30 March 2027" (texts "calendar-value"))))
  (check (member "Tue 23 Mar, Tue 30 Mar" (texts "calendar-value")))
  (press! "q"))

(test "the first of a series: f is not offered, and editing Repeat offers f and a only"
  (go-to! "swim" "2027-03-16")
  (press! "e")
  (field! "Title" "laps")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (check (not (string-contains (entries) "this and later ones")))
  (press! "q")
  (wait-until (lambda () (null? (elements "transient-title"))))
  (press! "C-c C-k")
  (go-to! "swim" "2027-03-23")
  (press! "e")
  (field! "Repeat" "every 2 weeks")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (check (not (string-contains (entries) "only this one")))
  (check (string-contains (entries) "this and later ones"))
  (check (string-contains (entries) "all of them"))
  (press! "q")
  (wait-until (lambda () (null? (elements "transient-title"))))
  (press! "C-c C-k"))

(test "this and later ones: the series is split, and one C-/ makes it whole again"
  (go-to! "swim" "2027-03-23")
  (press! "e")
  (field! "When" "tue 23 mar 2027 8:00-9:00")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "f")
  (wait-until (lambda () (equal? "Saved swim" (done))))
  (check-equal? '(420 480 480)
    (map (lambda (w) (cadr w)) (whens "swim")))
  (press! "C-/")
  (wait-until (lambda () (equal? '(420 420 420) (map cadr (whens "swim"))))))

(test "delete: D on one that repeats asks which, and a removes the series; C-/ brings it back"
  (go-to! "swim" "2027-03-23")
  (press! "D")
  (wait-until (lambda () (string-contains (menu) "Delete a repeating event: swim")))
  (press! "a")
  (wait-until (lambda () (null? (all "swim"))))
  (press! "C-/")
  (wait-until (lambda () (= 3 (length (all "swim"))))))

(test "move far: t asks a date, a time or both, and of a series asks which"
  (go-to! "swim" "2027-03-16")
  (press! "t")
  (type! "17 mar 2027 6pm")
  (wait-until (lambda () (string-contains (prompt-said) "Wed 17 Mar, 18:00 · RET moves")))
  (press! "RET")
  (wait-until (lambda () (string-contains (menu) "Move a repeating event")))
  (press! "o")
  (wait-until (lambda () (member '("2027-03-17" 1080 1140) (whens "swim"))))
  (wait-until (lambda () (equal? "Moved swim to Wed 17 Mar, 18:00." (done))))
  (press! "C-/")
  (wait-until (lambda () (member '("2027-03-16" 420 480) (whens "swim")))))

(test "move far on a single event, and on a phone by the page's Move button"
  (go-to! "Planning" "2027-03-10")
  (press! "t")
  (type! "12 mar 10:00")
  (press! "RET")
  (wait-until (lambda () (equal? '(("2027-03-12" 600 630)) (whens "Planning"))))
  (press! "o")
  (wait-until (lambda () (button "Move  t")))
  (click! (button "Move  t"))
  (type! "10 mar 2027 9:30")
  (press! "RET")
  (wait-until (lambda () (equal? '(("2027-03-10" 570 600)) (whens "Planning")))))

(test "edit: When takes fri 14:00-15:30, 12-14 jan and all day, and a line not changed keeps its bytes"
  (go-to! "Planning" "2027-03-10")
  (let ([before (data "Planning")])
    (press! "e")
    (check-equal? "wed 10 mar 2027 9:30-10:00" (field "When"))
    (field! "Title" "Planning day")
    (save!)
    (wait-until (lambda () (= 1 (length (all "Planning day")))))
    (check-equal? (list (car (lines-starting "Planning day" "DTSTART")) (car (lines-starting "Planning day" "DESCRIPTION")))
      (let ([lines-of (lambda (text prefix)
                        (let loop ([i 0] [start 0])
                          (cond
                            [(char=? #\newline (string-ref text i))
                             (let ([line (substring text start i)])
                               (if (and (>= (string-length line) (string-length prefix))
                                        (string=? prefix (substring line 0 (string-length prefix))))
                                   line
                                   (loop (+ i 1) (+ i 1))))]
                            [else (loop (+ i 1) start)])))])
        (list (lines-of before "DTSTART") (lines-of before "DESCRIPTION"))))))

(test "edit, then every kind of When is read back in words"
  (go-to! "Planning day" "2027-03-10")
  (press! "e")
  (field! "When" "fri 14:00-15:30")
  (check (echo-of "14:00 to 15:30, 1 h 30"))
  (field! "When" "12-14 jan 2027")
  (check (echo-of "12 January 2027 to Thursday 14 January 2027, 3 days"))
  (field! "When" "14 jan 2027 - 12 jan 2027")
  (check (echo-of "It ends before it starts"))
  (press! "C-c C-k"))

(test "all day and time: turning all day off gives 9:00 to 10:00, on again drops the hours and says so"
  (go-to! "Planning day" "2027-03-10")
  (press! "e")
  (field! "When" "wed 10 mar 2027 all day")
  (check (echo-of "the hours are dropped"))
  (save!)
  (wait-until (lambda () (equal? '(("2027-03-10" "2027-03-11")) (whens "Planning day"))))
  (go-to! "Planning day" "2027-03-10")
  (press! "e")
  (check-equal? "wed 10 mar 2027 all day" (field "When"))
  (field! "When" "wed 10 mar 2027")
  (check (echo-of "all day was removed: write it to keep it"))
  (save!)
  (wait-until (lambda () (equal? '(("2027-03-10" 540 600)) (whens "Planning day")))))

(test "a change that arrived meanwhile: nothing is written, the fields are said, and C-c C-c again saves yours"
  (go-to! "Planning day" "2027-03-10")
  (press! "e")
  (field! "When" "wed 10 mar 2027 11:00")
  (sql! "update resource set data = cast(replace(cast(data as text), 'T090000', 'T080000') as blob), revision = revision + 1")
  (save!)
  (wait-until (lambda () (equal? "Changed meanwhile: When. C-c C-c again saves yours" (said))))
  (check-equal? '(("2027-03-10" 480 600)) (whens "Planning day"))
  (save!)
  (wait-until (lambda () (equal? '(("2027-03-10" 660 720)) (whens "Planning day")))))

(test "a change that arrived meanwhile to another line is kept beside yours"
  (go-to! "Planning day" "2027-03-10")
  (press! "e")
  (field! "Title" "Planning night")
  (sql! "update resource set data = cast(replace(cast(data as text), 'LOCATION:Room 2', 'LOCATION:Room 3') as blob), revision = revision + 1")
  (save!)
  (wait-until (lambda () (= 1 (length (all "Planning night")))))
  (check-equal? '("LOCATION:Room 3") (lines-starting "Planning night" "LOCATION")))

(test "a form whose instance was deleted meanwhile says so, and C-c C-c again adds it as a new event"
  (go-to! "swim" "2027-03-23")
  (press! "e")
  (field! "Title" "swim late")
  (let* ([id (id "swim")] [seen (calendar/store:data id)])
    (calendar/store:change! id seen
      (calendar/event:text
        (calendar/event:delete-instance (calendar/event:parse seen) "2027-03-23T07:00:00" (current-instant) '()))))
  (save!)
  (wait-until (lambda () (equal? "This one was deleted or moved meanwhile; C-c C-c again adds it as a new event" (said))))
  (save!)
  (wait-until (lambda () (= 1 (length (all "swim late")))))
  (check-equal? '(("2027-03-23" 420 480)) (whens "swim late"))
  (check-equal? 2 (length (all "swim"))))

(test "open two forms, and each saves its own event"
  (go-to! "Planning night" "2027-03-10")
  (press! "e")
  (field! "Where" "One")
  (let ([first (views:buffer (layout:selected-view))])
    (go-to! "lunch with Bo" "2027-03-12")
    (press! "e")
    (field! "Where" "Two")
    (save!)
    (wait-until (lambda () (equal? '("LOCATION:Two") (lines-starting "lunch with Bo" "LOCATION"))))
    (layout:switch-to-buffer first)
    (save!)
    (wait-until (lambda () (equal? '("LOCATION:One") (lines-starting "Planning night" "LOCATION"))))))

(test "change calendar: the form's Calendar line moves it, and a name no calendar has is said"
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db "insert into calendar (account, url, name, writable, sync) select id, '', 'Other', 1, 0 from account where kind = 'local'")
    (sqlite-close db))
  (calendar/store:refresh!)
  (go-to! "Planning night" "2027-03-10")
  (press! "e")
  (field! "Calendar" "Nowhere")
  (check (echo-of "No calendar of that name takes changes: Nowhere"))
  (field! "Calendar" "Oth")
  (press! "TAB")
  (wait-until (lambda () (equal? "Other" (field "Calendar"))))
  (save!)
  (wait-until (lambda ()
                (equal? '("Other") (map (lambda (o) (calendar/store:calendar-name (calendar/store:occurrence-calendar o)))
                                     (all "Planning night"))))))

(test "duplicate: C opens a copy without attendees, dated as it is, keeping what Tuna does not show"
  (calendar/store:add! 1
    (string->utf8 (string-append "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//O//EN\nBEGIN:VEVENT\nUID:meet@x.example\n"
      "DTSTAMP:20270101T000000Z\nSUMMARY:Meet\nDTSTART:20270315T100000Z\nDTEND:20270315T110000Z\n"
      "ORGANIZER:mailto:ana@x.example\nATTENDEE;PARTSTAT=ACCEPTED;CN=Ana Ruiz:mailto:ana@x.example\n"
      "ATTENDEE;PARTSTAT=TENTATIVE;CN=Dee Park:mailto:dee@x.example\nATTACH:http://files.example/1\nX-KEPT:yes\n"
      "BEGIN:VALARM\nACTION:DISPLAY\nTRIGGER:-PT10M\nEND:VALARM\nEND:VEVENT\nEND:VCALENDAR\n")))
  (go-to! "Meet" "2027-03-15")
  (press! "C")
  (wait-until (lambda () (equal? "*duplicate event*" (buffer-name))))
  (check-equal? "mon 15 mar 2027 10:00-11:00" (field "When"))
  (save!)
  (wait-until (lambda () (= 2 (length (all "Meet")))))
  (let ([copies (map (lambda (o) (utf8->string (calendar/store:data (car (calendar/store:occurrence-ref o))))) (all "Meet"))])
    (check-equal? 1 (length (filter (lambda (d) (string-contains d "ATTENDEE")) copies)))
    (check-equal? 2 (length (filter (lambda (d) (string-contains d "X-KEPT:yes")) copies)))
    (check-equal? 2 (length (filter (lambda (d) (string-contains d "BEGIN:VALARM")) copies)))
    (check-equal? 2 (length (filter (lambda (d) (string-contains d "ATTACH")) copies)))))

(test "see an invitation and keep reminders: the page lists who is invited, their answers and the reminder"
  (go-to! "Meet" "2027-03-15")
  (press! "o")
  (wait-until (lambda () (member "10 min before" (texts "calendar-value"))))
  (check (member "2 people" (texts "calendar-section")))
  (check (find (lambda (line) (string-contains line "Ana Ruiz")) (texts "calendar-guest")))
  (check (find (lambda (line) (string-contains line "maybe")) (texts "calendar-guest")))
  (press! "q"))

(test "see the series: a rule Tuna cannot show in words says so, and its other fields are edited"
  (calendar/store:add! 1
    (string->utf8 (string-append "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//O//EN\nBEGIN:VEVENT\nUID:odd@x.example\n"
      "DTSTAMP:20270101T000000Z\nSUMMARY:Odd rule\nDTSTART:20270308T100000Z\nDTEND:20270308T110000Z\n"
      "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2;COUNT=4\nEND:VEVENT\nEND:VCALENDAR\n")))
  (go-to! "Odd rule" "2027-03-30")
  (press! "o")
  (wait-until (lambda () (member "by a rule Tuna cannot edit" (texts "calendar-value"))))
  (press! "e")
  (check-equal? "by a rule Tuna cannot edit" (field "Repeat"))
  (field! "Title" "Still odd")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "a")
  (wait-until (lambda () (pair? (all "Still odd"))))
  (check-equal? 1 (length (lines-starting "Still odd" "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2;COUNT=4"))))

(test "a deleted event's open form is kept: C-c C-c says so, and again adds it as a new one"
  (go-to! "lunch with Bo" "2027-03-12")
  (press! "e")
  (let ([form (views:buffer (layout:selected-view))])
    (field! "Where" "Somewhere else")
    (calendar/store:remove! (id "lunch with Bo") (calendar/store:data (id "lunch with Bo")))
    (save!)
    (wait-until (lambda () (equal? "This event was deleted meanwhile; C-c C-c again adds it as a new one" (said))))
    (check-equal? '() (all "lunch with Bo"))
    (save!)
    (wait-until (lambda () (= 1 (length (all "lunch with Bo")))))
    (check-equal? '("LOCATION:Somewhere else") (lines-starting "lunch with Bo" "LOCATION"))))

(test "edit: a read-only calendar says so and opens nothing"
  (sql! "update calendar set writable = 0 where name = 'On this computer'")
  (go-to! "Meet" "2027-03-15")
  (press! "g")
  (press! "e")
  (wait-until (lambda () (equal? "On this computer is read-only" (said))))
  (check-equal? "*calendar*" (buffer-name))
  (sql! "update calendar set writable = 1 where name = 'On this computer'"))

(define (form-buffer) (buffers:find "*new event*"))

(define (leave-with-q! position)
  "Presses q with point at POSITION of the form, and checks that the form is left and kept."
  (views:set-point! (layout:selected-view) position)
  (press! "q")
  (wait-until (lambda () (equal? "*calendar*" (buffer-name))))
  (check (buffers:live? (form-buffer)))
  (layout:switch-to-buffer (form-buffer)))

(test "q in the form types a q where text can be typed, and elsewhere leaves the form, which stays"
  (go-to! "Meet" "2027-03-15")
  (press! "C-u c")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (press! "q")
  (check-equal? "q" (field "Title"))
  (views:set-point! (layout:selected-view) (value-position "Where"))
  (press! "q")
  (check-equal? "q" (field "Where"))
  (let ([notes (lambda () (document:length (buffers:document (views:buffer (layout:selected-view)))))])
    (views:set-point! (layout:selected-view) (- (notes) 1))
    (press! "q")
    (check-equal? "\nq" (substring (body) (- (string-length (body)) 2) (string-length (body)))))
  (let ([text (body)])
    ;; On a label, at the start of the first and of a later one, and on the
    ;; blank line.
    (leave-with-q! 1)
    (leave-with-q! 4)
    (leave-with-q! (- (value-position "Zone") 10))
    (leave-with-q! (+ 1 (let loop ([i 0]) (if (string=? "\n\n" (substring (body) i (+ i 2))) (+ i 1) (loop (+ i 1))))))
    (check-equal? text (body)))
  (press! "C-c C-k"))

;; The title and when lines of the page the calendar opened beside it.
(define (page-says) (append (texts "calendar-page-title") (texts "calendar-page-when")))

(define (page-says? part) (exists (lambda (text) (string-contains text part)) (page-says)))

(test "the page of an event moved shows it where it now is, whether one, later or all moved"
  (calendar/store:add! 1
    (string->utf8 (string-append "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//O//EN\nBEGIN:VEVENT\nUID:yoga@x.example\n"
      "DTSTAMP:20270101T000000Z\nSUMMARY:Yoga\nDTSTART:20270503T100000Z\nDTEND:20270503T110000Z\n"
      "RRULE:FREQ=WEEKLY;COUNT=4\nEND:VEVENT\nEND:VCALENDAR\n")))
  (go-to! "Yoga" "2027-05-10")
  (press! "o")
  (wait-until (lambda () (page-says? "10 May")))
  (press! "t")
  (type! "27 may 6pm")
  (press! "RET")
  (wait-until (lambda () (string-contains (menu) "Move a repeating event")))
  (press! "o")
  (wait-until (lambda () (page-says? "27 May")))
  (check (page-says? "Yoga"))
  (press! "e")
  (field! "When" "2 jun 9:00-10:00")
  (save!)
  (wait-until (lambda () (string-contains (menu) "repeating")))
  (press! "o")
  (wait-until (lambda () (page-says? "2 June")))
  (press! "q")
  (go-to! "Yoga" "2027-05-17")
  (press! "o")
  (wait-until (lambda () (page-says? "17 May")))
  (press! "t")
  (type! "14 jun 6pm")
  (press! "RET")
  (wait-until (lambda () (string-contains (menu) "Move a repeating event")))
  (press! "f")
  (wait-until (lambda () (page-says? "14 June")))
  (check (page-says? "Yoga"))
  (press! "t")
  (type! "30 jun 7pm")
  (press! "RET")
  (wait-until (lambda () (string-contains (menu) "Move a repeating event")))
  (press! "a")
  (wait-until (lambda () (page-says? "30 June")))
  (check (page-says? "Yoga"))
  (press! "q"))

(define (ghosts) (filter (lambda (e) (test-user:element-attribute e "data-ghost")) (elements "calendar-event")))

(test "a form's ghost goes when its window is closed, comes back with it, and goes when its event is deleted"
  (jump! "10 mar 2027")
  (press! "C-u c")
  (wait-until (lambda () (equal? "*new event*" (buffer-name))))
  (type! "Haunt")
  (field! "When" "15:00")
  (wait-until (lambda () (pair? (ghosts))))
  (let ([form (views:buffer (layout:selected-view))])
    (press! "C-x 0")
    (wait-until (lambda () (null? (ghosts))))
    (layout:display-buffer form layout:display-in-other-view)
    (wait-until (lambda () (pair? (ghosts))))
    (layout:switch-to-buffer form)
    (press! "C-c C-k"))
  (add! "Walk" (at 3 10 8 0) (at 3 10 9 0))
  (go-to! "Walk" "2027-03-10")
  (press! "e")
  (field! "When" "16:00")
  (wait-until (lambda () (pair? (ghosts))))
  (calendar/store:remove! (id "Walk") (calendar/store:data (id "Walk")))
  (wait-until (lambda () (null? (ghosts))))
  (press! "C-c C-k"))
