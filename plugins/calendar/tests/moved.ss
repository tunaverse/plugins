#!tuna
(import (tuna) (test) (calendar event)
        (only (datetime) make-instant make-plain-date make-plain-date-time plain-date-time->zoned-date-time time-zone))

(define london (time-zone "Europe/London"))

(define stamp (make-instant 0 0))

(define (lines . lines) (string->utf8 (fold-left (lambda (all line) (string-append all line "\n")) "" lines)))

(define (event . properties)
  (calendar/event:parse (apply lines
           (append (list "BEGIN:VCALENDAR" "VERSION:2.0" "PRODID:-//Example//EN" "BEGIN:VEVENT" "UID:a@calendar.example"
                     "DTSTAMP:20260101T000000Z" "SUMMARY:Talk")
             properties
             (list "END:VEVENT" "END:VCALENDAR")))))

(define (at day hour minute)
  (plain-date-time->zoned-date-time (make-plain-date-time 2027 3 day hour minute) london))

;; The lines of DATA that say when the event is, and how often it changed.
(define (when-lines data)
  (filter (lambda (line)
            (exists (lambda (name) (and (>= (string-length line) (string-length name))
                                        (string=? name (substring line 0 (string-length name)))))
              '("DTSTART" "DTEND" "DURATION" "SEQUENCE")))
    (let loop ([chars (string->list (utf8->string data))] [line '()] [out '()])
      (cond
        [(null? chars) (reverse out)]
        [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) out))]
        [else (loop (cdr chars) (cons (car chars) line) out)]))))

(define (moved calendars from to addresses)
  (calendar/event:edit calendars "" 'all (calendar/event:make-change #f #f #f from to #f #f) stamp addresses))

(define (moved-lines calendars from to)
  (when-lines (calendar/event:text (moved calendars from to '("me@calendar.example")))))

(define (has? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(test "a moved event keeps the zone it was written in"
  (check-equal? '("DTSTART;TZID=America/New_York:20270310T090000" "DTEND;TZID=America/New_York:20270310T100000" "SEQUENCE:1")
    (moved-lines (event "DTSTART;TZID=America/New_York:20270309T090000" "DTEND;TZID=America/New_York:20270309T100000")
      (at 10 14 0) (at 10 15 0))))

(test "a moved event written in UTC stays in UTC, and a floating one floating"
  (check-equal? '("DTSTART:20270310T140000Z" "DTEND:20270310T150000Z" "SEQUENCE:1")
    (moved-lines (event "DTSTART:20270309T090000Z" "DTEND:20270309T100000Z") (at 10 14 0) (at 10 15 0)))
  (check-equal? '("DTSTART:20270310T140000" "DTEND:20270310T150000" "SEQUENCE:1")
    (moved-lines (event "DTSTART:20270309T090000" "DTEND:20270309T100000") (at 10 14 0) (at 10 15 0))))

(test "a moved event of whole days is written in dates"
  (check-equal? '("DTSTART;VALUE=DATE:20270312" "DTEND;VALUE=DATE:20270314" "SEQUENCE:1")
    (moved-lines (event "DTSTART;VALUE=DATE:20270308" "DTEND;VALUE=DATE:20270310")
      (make-plain-date 2027 3 12) (make-plain-date 2027 3 14))))

(test "a moved event with a length in place of an end gets an end"
  (check-equal? '("DTSTART:20270310T140000Z" "DTEND:20270310T150000Z" "SEQUENCE:1")
    (moved-lines (event "DTSTART:20270309T090000Z" "DURATION:PT1H") (at 10 14 0) (at 10 15 0))))

(test "a moved event of another organiser keeps its sequence"
  (check-equal? '("DTSTART:20270310T140000Z" "DTEND:20270310T150000Z" "SEQUENCE:4")
    (moved-lines (event "DTSTART:20270309T090000Z" "DTEND:20270309T100000Z" "SEQUENCE:4" "ORGANIZER:mailto:ana@calendar.example")
      (at 10 14 0) (at 10 15 0))))

(test "a moved event keeps what it has besides its times"
  (let ([kept (utf8->string
                (calendar/event:text (moved (event "DTSTART:20270309T090000Z" "DTEND:20270309T100000Z" "X-OTHER;X-A=1:kept"
                               "BEGIN:VALARM" "ACTION:DISPLAY" "TRIGGER:-PT10M" "END:VALARM")
                        (at 10 14 0) (at 10 15 0) '())))])
    (check (has? kept "X-OTHER;X-A=1:kept\n"))
    (check (has? kept "BEGIN:VALARM\n"))
    (check (has? kept "SUMMARY:Talk\n"))))

(test "a moved event in a zone the file alone defines is written in that zone"
  (check-equal? '("DTSTART;TZID=Harbour Standard Time:20270310T160000" "DTEND;TZID=Harbour Standard Time:20270310T170000" "SEQUENCE:1")
    (filter (lambda (line) (not (string=? line "DTSTART:19700101T000000")))
      (moved-lines
        (calendar/event:parse
          (lines "BEGIN:VCALENDAR" "VERSION:2.0" "PRODID:-//Example//EN"
            "BEGIN:VTIMEZONE" "TZID:Harbour Standard Time" "BEGIN:STANDARD" "DTSTART:19700101T000000"
            "TZOFFSETFROM:+0200" "TZOFFSETTO:+0200" "END:STANDARD" "END:VTIMEZONE"
            "BEGIN:VEVENT" "UID:a@calendar.example" "DTSTAMP:20260101T000000Z"
            "DTSTART;TZID=Harbour Standard Time:20270309T090000" "DTEND;TZID=Harbour Standard Time:20270309T100000"
            "END:VEVENT" "END:VCALENDAR"))
        (at 10 14 0) (at 10 15 0)))))

(define (zone-part calendars)
  (let ([data (utf8->string (calendar/event:text calendars))])
    (let loop ([i 0])
      (if (string=? "BEGIN:VEVENT" (substring data i (+ i 12))) (substring data 0 i) (loop (+ i 1))))))

(test "a moved event's zone definition covers the years it moved to"
  (let* ([before (calendar/event:new "a@calendar.example" stamp "Talk" "" (at 9 9 0) (at 9 10 0))]
         [later (lambda (day) (plain-date-time->zoned-date-time (make-plain-date-time 2029 3 day 9 0) london))])
    (check (not (has? (zone-part before) "2029")))
    (check (has? (zone-part (moved before (later 28) (later 29) '())) "2029"))))
