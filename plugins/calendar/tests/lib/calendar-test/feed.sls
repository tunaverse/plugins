#!tuna
(plugin (calendar-test feed))
(import)

(define (event uid title start end . more)
  "Returns iCalendar data of one event of UID and TITLE from START to END, written as DTSTART writes them, with the lines MORE."
  (format "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//Test//EN\r\nBEGIN:VEVENT\r\nUID:~a\r\nDTSTAMP:20270101T000000Z\r\nDTSTART:~a\r\nDTEND:~a\r\nSUMMARY:~a\r\n~{~a\r\n~}END:VEVENT\r\nEND:VCALENDAR\r\n"
    uid start end title more))
