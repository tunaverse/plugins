#!tuna
(import (tuna) (test) (property) (calendar merge))

;; An event as its fields, each a name and the lines it is written in, so a
;; field can be told apart in the merged text.
(define %fields
  '((title "SUMMARY:one" "SUMMARY:two" "SUMMARY:three")
    (where "LOCATION:hall" "LOCATION:park" #f)
    (notes "DESCRIPTION:bring cake" "DESCRIPTION:bring tea" #f)
    (when "DTSTART:20270310T090000Z\r\nDTEND:20270310T100000Z"
          "DTSTART:20270310T110000Z\r\nDTEND:20270310T120000Z"
          "DTSTART:20270311T090000Z\r\nDTEND:20270311T100000Z")
    (guest-ana "ATTENDEE;PARTSTAT=NEEDS-ACTION:mailto:ana@x.example"
               "ATTENDEE;PARTSTAT=ACCEPTED:mailto:ana@x.example" #f)
    (guest-bo "ATTENDEE:mailto:bo@x.example" "ATTENDEE;CN=Bo:mailto:bo@x.example" #f)
    (alarm "BEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT5M\r\nEND:VALARM"
           "BEGIN:VALARM\r\nACTION:DISPLAY\r\nTRIGGER:-PT10M\r\nEND:VALARM" #f)
    (other "X-OTHER:1" "X-OTHER:2" #f)))

(define (%value event field) (cdr (assq field event)))

(define (%with event field value)
  (map (lambda (entry) (if (eq? (car entry) field) (cons field value) entry)) event))

(define (%lines event)
  (let ([ordered (append (remp (lambda (e) (eq? (car e) 'alarm)) event) (filter (lambda (e) (eq? (car e) 'alarm)) event))])
    (filter values (map cdr ordered))))

(define (%data event . extra)
  (string->utf8
    (apply string-append
      "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//T//EN\nBEGIN:VEVENT\nUID:u\n"
      (append
        (map (lambda (line) (string-append (%unix line) "\n")) (append extra (%lines event)))
        '("END:VEVENT\nEND:VCALENDAR\n")))))

(define (%unix text) (list->string (remv #\return (string->list text))))

(define (%contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (%holds? data value) (%contains? (utf8->string data) (string-append (%unix value) "\n")))

(define (%event choices)
  (map (lambda (field choice) (cons (car field) (list-ref (cdr field) (mod choice (length (cdr field))))))
    %fields choices))

;; The changes CHOICES make to BASE: for each field, none, or one of its
;; values.
(define (%changed base choices)
  (fold-left
    (lambda (event field choice)
      (let ([values (cdr field)])
        (if (< choice (length values))
            (%with event (car field) (list-ref values choice))
            event)))
    base %fields choices))

(define (%changed-fields base version)
  (filter (lambda (f) (not (equal? (%value base f) (%value version f)))) (map car %fields)))

(define choices (list-of (integer-in 0 8) 8 8))

(define (%label field)
  (case field
    [(title) "Title"] [(where) "Where"] [(notes) "Notes"] [(when) "When"]
    [(guest-ana guest-bo) "Guests"] [(alarm) "Alarms"] [(other) "X-OTHER"]))

(define (%check-has data event fields)
  (for-each
    (lambda (f)
      (let ([value (%value event f)])
        (cond
          [value (check (%holds? data value))]
          ;; A field taken away leaves none of its values.
          [else (for-each (lambda (v) (when v (check (not (%holds? data v))))) (cdr (assq f %fields)))])))
    fields))

(test "changes to different fields are both kept, and nothing else changes"
  (check-property ([b choices] [m choices] [t choices])
    (let* ([base (%event b)] [mine (%changed base m)] [theirs (%changed base t)]
           [mine-changed (%changed-fields base mine)]
           [theirs (fold-left (lambda (e f) (%with e f (%value base f))) theirs mine-changed)]
           [theirs-changed (%changed-fields base theirs)])
      (let-values ([(data clashes) (calendar/merge:merge (%data base) (%data mine) (%data theirs))])
        (check-equal? '() clashes)
        (%check-has data mine mine-changed)
        (%check-has data theirs theirs-changed)
        (%check-has data base (remp (lambda (f) (or (memq f mine-changed) (memq f theirs-changed))) (map car %fields)))))))

(test "a field both changed to different values is a conflict, and each side keeps the rest of both"
  (check-property ([b choices] [m choices] [t choices])
    (let* ([base (%event b)] [mine (%changed base m)] [theirs (%changed base t)]
           [mine-changed (%changed-fields base mine)]
           [theirs-changed (%changed-fields base theirs)]
           [clashing (filter (lambda (f) (and (memq f theirs-changed) (not (equal? (%value mine f) (%value theirs f)))))
                       mine-changed)]
           [only-mine (remp (lambda (f) (memq f theirs-changed)) mine-changed)]
           [only-theirs (remp (lambda (f) (memq f mine-changed)) theirs-changed)])
      (let-values ([(data clashes) (calendar/merge:merge (%data base) (%data mine) (%data theirs))])
        (if (null? clashing)
            (begin
              (check-equal? '() clashes)
              (%check-has data mine mine-changed)
              (%check-has data theirs theirs-changed))
            (begin
              (check (not data))
              (check (for-all (lambda (f) (member (%label f) clashes)) clashing))
              (check (for-all (lambda (label) (exists (lambda (f) (string=? label (%label f))) clashing)) clashes))
              (let ([mine-side (calendar/merge:keep-mine (%data base) (%data mine) (%data theirs))]
                    [their-side (calendar/merge:keep-theirs (%data base) (%data mine) (%data theirs))])
                (%check-has mine-side mine (append only-mine clashing))
                (%check-has mine-side theirs only-theirs)
                (%check-has their-side theirs (append only-theirs clashing))
                (%check-has their-side mine only-mine))))))))

(test "a change on one side alone goes back byte for byte"
  (check-property ([b choices] [m choices])
    (let* ([base (%data (%event b))] [mine (%data (%changed (%event b) m) "X-LONG:1234567890")])
      (let-values ([(data clashes) (calendar/merge:merge base base mine)])
        (check (bytevector=? data mine)))
      (let-values ([(data clashes) (calendar/merge:merge base mine base)])
        (check (bytevector=? data mine)))
      (let-values ([(data clashes) (calendar/merge:merge base mine mine)])
        (check (bytevector=? data mine))))))

(test "another order of an alarm's lines differs in no field"
  (check (calendar/merge:same?
           (%data '() "BEGIN:VALARM\nACTION:DISPLAY\nTRIGGER:-PT5M\nDESCRIPTION:soon\nEND:VALARM")
           (%data '() "BEGIN:VALARM\nDESCRIPTION:soon\nTRIGGER:-PT5M\nACTION:DISPLAY\nEND:VALARM"))))

(test "another order of the lines, and new stamps, differ in no field"
  (check-property ([b choices] [turn (integer-in 0 7)])
    (let* ([event (%event b)]
           [turned (append (list-tail event turn) (list-head event turn))])
      (check (calendar/merge:same? (%data event "DTSTAMP:20270101T000000Z" "SEQUENCE:1")
               (%data turned "DTSTAMP:20270202T000000Z" "SEQUENCE:4" "LAST-MODIFIED:20270202T000000Z"))))))

(test "a write is found in the server's text only when each field it changed has its value there"
  (check-property ([b choices] [s choices] [t choices])
    (let* ([base (%event b)] [sent (%changed base s)] [there (%changed sent t)]
           [changed (%changed-fields base sent)])
      (check (calendar/merge:keeps-changes? (%data base) (%data sent) (%data sent)))
      (unless (null? changed)
        (check (not (calendar/merge:keeps-changes? (%data base) (%data sent) (%data base)))))
      (check-equal? (for-all (lambda (f) (equal? (%value there f) (%value sent f))) changed)
        (calendar/merge:keeps-changes? (%data base) (%data sent) (%data there))))))

(define (%series lines . instances)
  (string->utf8
    (apply string-append
      "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//T//EN\nBEGIN:VEVENT\nUID:s\nSUMMARY:Standup\n"
      lines "END:VEVENT\n"
      (append instances '("END:VCALENDAR\n")))))

(define (%instance day title)
  (format "BEGIN:VEVENT\nUID:s\nRECURRENCE-ID:202703~aT090000Z\nDTSTART:202703~aT100000Z\nDTEND:202703~aT101500Z\nSUMMARY:~a\nEND:VEVENT\n"
    day day day title))

(define %weekly "DTSTART:20270301T090000Z\nDTEND:20270301T091500Z\nRRULE:FREQ=WEEKLY\n")
(define %later "DTSTART:20270301T130000Z\nDTEND:20270301T131500Z\nRRULE:FREQ=WEEKLY\n")

(define (%merged base mine theirs)
  (call-with-values (lambda () (calendar/merge:merge base mine theirs)) list))

(test "skipped dates of both sides apply"
  (let ([data (car (%merged (%series %weekly)
                     (%series (string-append %weekly "EXDATE:20270308T090000Z\n"))
                     (%series (string-append %weekly "EXDATE:20270315T090000Z\n"))))])
    (check (%holds? data "EXDATE:20270308T090000Z"))
    (check (%holds? data "EXDATE:20270315T090000Z"))))

(test "a series moved on one side and an instance changed on the other conflict, and each side keeps its times whole"
  (let ([base (%series %weekly)] [mine (%series %later)] [theirs (%series %weekly (%instance "08" "Long standup"))])
    (check-equal? '(#f ("When")) (%merged base mine theirs))
    (let ([kept (calendar/merge:keep-mine base mine theirs)])
      (check (%holds? kept "DTSTART:20270301T130000Z"))
      (check (not (%holds? kept "SUMMARY:Long standup"))))
    (let ([kept (calendar/merge:keep-theirs base mine theirs)])
      (check (%holds? kept "DTSTART:20270301T090000Z"))
      (check (%holds? kept "SUMMARY:Long standup")))))

(test "an instance changed on one side and skipped on the other is a conflict"
  (check-equal? '(#f ("When"))
    (%merged (%series %weekly) (%series %weekly (%instance "08" "Moved"))
      (%series (string-append %weekly "EXDATE:20270308T090000Z\n")))))

(test "instances changed on both sides are merged each by itself"
  (let ([data (car (%merged (%series %weekly) (%series %weekly (%instance "08" "Mine"))
                     (%series %weekly (%instance "15" "Theirs"))))])
    (check (%holds? data "SUMMARY:Mine"))
    (check (%holds? data "SUMMARY:Theirs"))))

(define (%zoned title place)
  (string->utf8
    (format "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//T//EN\nBEGIN:VEVENT\nUID:z\nDTSTART;TZID=Europe/London:20270310T090000\nSUMMARY:~a\nLOCATION:~a\nEND:VEVENT\nBEGIN:VTIMEZONE\nTZID:Europe/London\nBEGIN:STANDARD\nDTSTART:19701025T020000\nTZOFFSETFROM:+0100\nTZOFFSETTO:+0000\nEND:STANDARD\nEND:VTIMEZONE\nEND:VCALENDAR\n"
      title place)))

(test "a merge leaves each component where the server has it"
  (let-values ([(data clashes) (calendar/merge:merge (%zoned "one" "hall") (%zoned "two" "hall") (%zoned "one" "park"))])
    (check-equal? (utf8->string (%zoned "two" "park")) (utf8->string data))))

(test "a write of which the server kept nothing is told from one it kept some of"
  (let ([base (%data (%event '(0 0 0 0 0 0 0 0)))]
        [sent (%data (%event '(1 0 0 0 0 0 0 0)))])
    (check (calendar/merge:keeps-none? base sent (%data (%event '(0 1 0 0 0 0 0 0)))))
    (check (not (calendar/merge:keeps-none? base sent sent)))
    (check (not (calendar/merge:keeps-none? base sent (%data (%event '(2 0 0 0 0 0 0 0))))))
    (check (not (calendar/merge:keeps-none? base (%data (%event '(1 1 0 0 0 0 0 0))) (%data (%event '(0 1 0 0 0 0 0 0))))))
    ;; One field not kept and the other since changed by someone else.
    (check (calendar/merge:keeps-none? base (%data (%event '(1 1 0 0 0 0 0 0))) (%data (%event '(2 0 0 0 0 0 0 0)))))))

(test "a new event is in the server's text when all of it is, whatever else is there"
  (check-property ([s choices])
    (let ([sent (%event s)])
      (check (calendar/merge:keeps-changes? #f (%data sent) (%data sent "X-SERVER:kept")))
      (check (not (calendar/merge:keeps-changes? #f (%data sent) (%data (%with sent 'title "SUMMARY:other"))))))))

(test "what differs between two versions is named"
  (check-equal? '("Where")
    (calendar/merge:differences
      (%data (%event '(0 0 0 0 0 0 0 0))) (%data (%event '(0 1 0 0 0 0 0 0))))))

(test "what each side keeps of a conflict is named"
  (check-equal? '(("Title") ("Where") ("Notes"))
    (call-with-values
      (lambda ()
        (calendar/merge:kept-apart (%data (%event '(0 0 0 0 0 0 0 0))) (%data (%event '(1 1 0 0 0 0 0 0)))
          (%data (%event '(2 0 1 0 0 0 0 0)))))
      list)))

(define (%series master-lines . overrides)
  (string->utf8
    (apply string-append "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//T//EN\nBEGIN:VEVENT\nUID:u\n"
      (append (map (lambda (l) (string-append l "\n")) master-lines) '("END:VEVENT\n")
        (apply append
          (map (lambda (lines)
                 (append '("BEGIN:VEVENT\nUID:u\n") (map (lambda (l) (string-append l "\n")) lines) '("END:VEVENT\n")))
            overrides))
        '("END:VCALENDAR\n")))))

(define %weekly '("SUMMARY:one" "LOCATION:hall" "DTSTART:20270301T090000Z" "DTEND:20270301T100000Z" "RRULE:FREQ=WEEKLY;COUNT=4"))

(define (%instance . lines)
  (append '("RECURRENCE-ID:20270308T090000Z") lines))

(test "one instance's time changed here and the series renamed there: both stand"
  (let*-values ([(base) (%series %weekly)]
                [(mine) (%series %weekly (%instance "SUMMARY:one" "LOCATION:hall" "DTSTART:20270309T110000Z" "DTEND:20270309T120000Z"))]
                [(theirs) (%series (cons "SUMMARY:renamed" (cdr %weekly)))]
                [(merged clashes) (calendar/merge:merge base mine theirs)])
    (check-equal? '() clashes)
    (check (%holds? merged "SUMMARY:renamed"))
    (check (%holds? merged "DTSTART:20270309T110000Z"))
    (check (not (%holds? merged "SUMMARY:one")))))

(test "the title of one instance here and its time there: both stand"
  (let*-values ([(base) (%series %weekly)]
                [(mine) (%series %weekly (%instance "SUMMARY:mine" "LOCATION:hall" "DTSTART:20270308T090000Z" "DTEND:20270308T100000Z"))]
                [(theirs) (%series %weekly (%instance "SUMMARY:one" "LOCATION:hall" "DTSTART:20270309T110000Z" "DTEND:20270309T120000Z"))]
                [(merged clashes) (calendar/merge:merge base mine theirs)])
    (check-equal? '() clashes)
    (check (%holds? merged "SUMMARY:mine"))
    (check (%holds? merged "DTSTART:20270309T110000Z"))))

(test "an instance changed here and deleted there is asked about"
  (let*-values ([(base) (%series %weekly)]
                [(mine) (%series %weekly (%instance "SUMMARY:mine" "DTSTART:20270308T090000Z" "DTEND:20270308T100000Z"))]
                [(theirs) (%series (append %weekly '("EXDATE:20270308T090000Z")))]
                [(merged clashes) (calendar/merge:merge base mine theirs)])
    (check-equal? '("When") clashes)))

(test "all moved here and an instance changed there is asked about"
  (let*-values ([(base) (%series %weekly)]
                [(mine) (%series '("SUMMARY:one" "LOCATION:hall" "DTSTART:20270302T090000Z" "DTEND:20270302T100000Z" "RRULE:FREQ=WEEKLY;COUNT=4"))]
                [(theirs) (%series %weekly (%instance "SUMMARY:theirs" "DTSTART:20270308T090000Z" "DTEND:20270308T100000Z"))]
                [(merged clashes) (calendar/merge:merge base mine theirs)])
    (check (member "When" clashes))))

;; A server that writes lines of its own into what it stores puts them back
;; after each write that leaves them out, so the change never counts as sent.
(define (%alarm trigger . lines)
  (append (list "BEGIN:VALARM" "ACTION:DISPLAY" (string-append "TRIGGER:" trigger)) lines '("END:VALARM")))

(test "keep mine keeps the server's own lines in an instance mine takes whole"
  (let* ([instance (lambda lines (apply %instance "SUMMARY:one" "DTSTART:20270308T090000Z" "DTEND:20270308T100000Z" lines))]
         [base (%series %weekly (apply instance (%alarm "-PT5M")))]
         [mine (%series (append (list-head %weekly 4) '("RRULE:FREQ=WEEKLY;COUNT=2"))
                 (apply instance (%alarm "-PT5M")))]
         [theirs (%series %weekly (apply instance "X-SERVER:kept" (%alarm "-PT5M" "X-ALARM:kept")))])
    (check-equal? '(#f ("When"))
      (call-with-values (lambda () (calendar/merge:merge base mine theirs)) list))
    (let ([kept (calendar/merge:keep-mine base mine theirs)])
      (check (%holds? kept "RRULE:FREQ=WEEKLY;COUNT=2"))
      (check (%holds? kept "X-SERVER:kept"))
      (check (%holds? kept "X-ALARM:kept")))))

(test "keep mine keeps the server's own lines in an alarm both changed"
  (let* ([event (lambda (alarm . lines) (%series (append %weekly lines alarm)))]
         [base (event (%alarm "-PT5M"))]
         [mine (event (%alarm "-PT10M"))]
         [theirs (event (%alarm "-PT5M" "X-WR-ALARMUID:a") "X-SERVER:kept")])
    (check-equal? '(#f ("Alarms"))
      (call-with-values (lambda () (calendar/merge:merge base mine theirs)) list))
    (let ([kept (calendar/merge:keep-mine base mine theirs)])
      (check (%holds? kept "TRIGGER:-PT10M"))
      (check (not (%holds? kept "TRIGGER:-PT5M")))
      (check (%holds? kept "X-WR-ALARMUID:a"))
      (check (%holds? kept "X-SERVER:kept")))))

(test "keep mine leaves out an alarm's lines when mine took the alarm away"
  (let* ([event (lambda alarms (%series (apply append %weekly alarms)))]
         [base (event (%alarm "-PT5M") (%alarm "-PT1H"))]
         [mine (event (%alarm "-PT1H"))]
         [theirs (event (%alarm "-PT5M" "X-ALARM:five") (%alarm "-PT1H" "X-ALARM:hour"))]
         [kept (calendar/merge:keep-mine base mine theirs)])
    (check (%holds? kept "X-ALARM:hour"))
    (check (not (%holds? kept "X-ALARM:five")))
    (check (not (%holds? kept "TRIGGER:-PT5M")))))
