#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar sync) (calendar screen)
        (calendar-test server) (calendar-test account) (calendar-test sides) (calendar-test page)
        (processes) (buffers) (document) (views) (layout) (modes)
        (command-picker) (completion) (minibuffer) (codicons) (only (datetime) make-plain-date))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(calendar-test/sides:start!)
(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define server (calendar-test/sides:server))
(define with-sent! calendar-test/sides:with-sent!)
(define server-change! calendar-test/sides:server-change!)
(define server-delete! calendar-test/sides:server-delete!)
(define server-titles calendar-test/sides:server-titles)
(define mode! calendar-test/sides:mode!)
(define clear! calendar-test/sides:clear!)
(define writes calendar-test/sides:writes)
(define contains? calendar-test/sides:contains?)
(define press! calendar-test/page:press!)
(define type! calendar-test/page:type!)
(define wait-until calendar-test/page:wait-until)
(define elements calendar-test/page:elements)
(define button calendar-test/page:button)
(define click! calendar-test/page:click!)
(define said calendar-test/page:said)
(define on calendar-test/page:on)

(define (text-of class)
  (apply string-append (map test-user:element-text (elements class))))

(define (question) (text-of "minibuffer-question"))
(define (asks! text)
  (wait-until (lambda () (not (equal? "" (question)))))
  (check-equal? text (question)))

(define (status)
  (let ([found (filter (lambda (e) (equal? "calendar:sync-state" (test-user:element-attribute e "data-segment")))
                 (elements "status-line-segment"))])
    (if (null? found) "" (test-user:element-text (car found)))))

(define (buffer-name)
  (let ([b (views:buffer (layout:selected-view))]) (and b (buffers:name b))))

(define (mark title)
  "Returns how the grid marks the event of TITLE: waiting, refused, conflict or #f."
  (let ([e (calendar-test/page:element-titled "calendar-event" title)])
    (and e (test-user:element-attribute e "data-state"))))

(define (sync!)
  (test-user:settle)
  (calendar-test/sides:sync!))

(define (go-to! title)
  "Puts point on the event of TITLE, on the 10th of March."
  (unless (equal? "*calendar*" (buffer-name))
    (press! "M-x") (type! "calendar:calendar") (press! "RET")
    (wait-until (lambda () (equal? "*calendar*" (buffer-name)))))
  (calendar-test/page:jump! "10 mar 2027")
  (wait-until (lambda () (pair? (elements "calendar-event"))))
  (let loop ([n 0])
    (unless (equal? title (on))
      (when (> n 8) (error 'go-to! "no such event on the day" title))
      (press! "C-n")
      (loop (+ n 1)))))

(define (open-page! title)
  (go-to! title)
  (press! "o")
  (wait-until (lambda () (equal? (string-append "*event " title "*") (buffer-name)))))

(define (page-text) (text-of "calendar-page"))
(define (box-text) (text-of "calendar-question"))
(define (check-box! part)
  (let ([text (box-text)])
    (if (contains? text part) (check #t) (check-equal? part text))))
(define (buttons) (map test-user:element-text (elements "ui-button")))

(define (fresh!)
  (for-each (lambda (b) (when (buffers:find b) (layout:switch-to-buffer (buffers:find "*calendar*"))))
    '())
  (with-sent! '(("Lunch" . 10))))

;; Lunch is at 9:00 on 10 March.
(fresh!)

(test "work offline: the status line says Offline and how many changes wait, and a changed event carries the upload mark"
  (go-to! "Lunch")
  (mode! "at PROPFIND /" "close")
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (equal? "waiting" (mark "Lunch"))))
  (sync!)
  (wait-until (lambda () (equal? "Offline · 1 change waiting" (status))))
  (mode! "at PROPFIND /" "")
  (sync!)
  (wait-until (lambda () (equal? "" (status))))
  (check-equal? #f (mark "Lunch")))

(define (refused!)
  (fresh!)
  (mode! "at PUT /dav/calendars/robin/work/" "error need-privileges")
  (go-to! "Lunch")
  (press! "M-<down>")
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (equal? "waiting" (mark "Lunch"))))
  (sync!)
  (mode! "at PUT /dav/calendars/robin/work/" ""))

(test "a change the server refuses: the status line says 1 change not sent, and the event is marked"
  (refused!)
  (wait-until (lambda () (equal? "1 change not sent" (status))))
  (go-to! "Lunch")
  (check-equal? "refused" (mark "Lunch")))

(test "a change the server refuses: its page says what was tried and the server's words, and offers put back, copy and try again"
  (open-page! "Lunch")
  (check-box! "You moved this to Wednesday 10 March 2027, 9:30–10:30. The server answered: need-privileges (HTTP 403).")
  (check-box! "Your change is kept on this computer. Others still see Wednesday 10 March 2027, 9:00–10:00.")
  (check (member "Put back  k" (buttons)))
  (check (member "Try again  R" (buttons)))
  (check (not (member "Delete  D" (buttons)))))

(test "M-x offers the answers to a change not sent on the event's page, and in no other buffer"
  (define (offered)
    (map (lambda (command) (modes:command-for-view? command (layout:selected-view)))
      (list calendar:keep-mine calendar:let-it-go calendar:keep-my-version calendar:delete-all-the-same
            calendar:keep-servers-version calendar:copy-to-calendar)))
  (define page (views:buffer (layout:selected-view)))
  (check-equal? '(#t #t #t #t #t #t) (offered))
  (layout:switch-to-buffer (buffers:make "elsewhere" ""))
  (check-equal? '(#f #f #f #f #f #f) (offered))
  (layout:switch-to-buffer page))

(test "a change the server refuses: R tries again, and the event is sent"
  (press! "R")
  (wait-until (lambda () (not (contains? (page-text) "Not sent"))))
  (press! "q")
  (sync!)
  (wait-until (lambda () (equal? "" (status))))
  (check (contains? (calendar-test/server:text server "work" "Lunch@calendar.example.ics") "DTSTART;TZID=Europe/London:20270310T093000")))

(test "C-/ on the event's page takes back the last change"
  (fresh!)
  (go-to! "Lunch")
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (equal? "waiting" (mark "Lunch"))))
  (sync!)
  (open-page! "Lunch")
  (check (contains? (page-text) "9:15–10:15"))
  (press! "C-/")
  (wait-until (lambda () (contains? (page-text) "9:00–10:00")))
  (sync!)
  (check (contains? (calendar-test/server:text server "work" "Lunch@calendar.example.ics") "DTSTART;TZID=Europe/London:20270310T090000")))

(test "a change the server refuses: k puts it back as the server has it"
  (refused!)
  (open-page! "Lunch")
  (press! "k")
  (wait-until (lambda () (equal? "" (status))))
  (check (contains? (page-text) "9:00–10:00"))
  (check-equal? #t (calendar-test/sides:agreement server)))

(test "a change the server refuses: a click on the status line opens its page"
  (refused!)
  (go-to! "Lunch")
  (click! (car (filter (lambda (e) (equal? "calendar:sync-state" (test-user:element-attribute e "data-segment")))
                 (elements "status-line-segment"))))
  (wait-until (lambda () (equal? "*event Lunch*" (buffer-name))))
  (check-box! "Not sent"))

(define (conflicted!)
  (fresh!)
  (server-change! "Lunch" "DTSTART" "DTSTART;TZID=Europe/London:20270310T110000")
  (server-change! "Lunch" "DTEND" "DTEND;TZID=Europe/London:20270310T120000")
  (server-change! "Lunch" "LOCATION" "LOCATION:Cafe")
  (go-to! "Lunch")
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (equal? "waiting" (mark "Lunch"))))
  (clear!)
  (sync!))

(test "changed in two places: the event is marked and nothing is sent"
  (conflicted!)
  (wait-until (lambda () (equal? "1 change not sent" (status))))
  (go-to! "Lunch")
  (check-equal? "conflict" (mark "Lunch"))
  (check-equal? 0 (writes)))

(test "changed in two places: the page shows what it was, both new values and which fields each side keeps"
  (open-page! "Lunch")
  (check-box! "Changed in two places")
  (check-box! "It was Wednesday 10 March 2027, 9:00–10:00.")
  (check-box! "Here: Wednesday 10 March 2027, 9:15–10:15")
  (check-box! "On the server: Wednesday 10 March 2027, 11:00–12:00")
  (check-box! "Either way keeps: Where (the server's).")
  (check (member "Keep mine  m" (buttons)))
  (check (member "Take the server's  s" (buttons)))
  (check (member "Keep both  b" (buttons))))

(test "changed in two places: m keeps mine"
  (press! "m")
  (wait-until (lambda () (not (contains? (page-text) "Changed in two places"))))
  (sync!)
  (let ([there (calendar-test/server:text server "work" "Lunch@calendar.example.ics")])
    (check (contains? there "DTSTART;TZID=Europe/London:20270310T091500"))
    (check (contains? there "LOCATION:Cafe"))))

(test "undo of keep mine gives the server its time back and keeps its other change"
  (press! "q")
  (go-to! "Lunch")
  (press! "C-/")
  (wait-until (lambda () (equal? "waiting" (mark "Lunch"))))
  (sync!)
  (let ([there (calendar-test/server:text server "work" "Lunch@calendar.example.ics")])
    (check (contains? there "DTSTART;TZID=Europe/London:20270310T110000"))
    (check (contains? there "LOCATION:Cafe"))))

(test "changed in two places: s takes the server's"
  (conflicted!)
  (open-page! "Lunch")
  (press! "s")
  (wait-until (lambda () (not (contains? (page-text) "Changed in two places"))))
  (sync!)
  (check (contains? (page-text) "11:00–12:00"))
  (check-equal? #t (calendar-test/sides:agreement server)))

(test "changed in two places: b keeps both as two events"
  (conflicted!)
  (open-page! "Lunch")
  (press! "b")
  (wait-until (lambda () (not (contains? (page-text) "Changed in two places"))))
  (sync!)
  (check-equal? 2 (length (calendar-test/server:names server "work"))))

(define (split-conflicted!)
  (fresh!)
  (calendar-test/sides:make! "Standup" 3 10 14)
  (calendar-test/sides:edit! "Standup" "RRULE" "RRULE:FREQ=WEEKLY;COUNT=4")
  (sync!)
  (unless (equal? "*calendar*" (buffer-name)) (press! "q"))
  (go-to! "Lunch")
  (calendar-test/page:jump! "24 mar 2027")
  (wait-until (lambda () (equal? "Standup" (on))))
  (press! "M-<down>")
  (press! "RET")
  (wait-until (lambda () (pair? (elements "transient-title"))))
  (press! "f")
  (wait-until (lambda () (equal? "waiting" (mark "Standup"))))
  (server-change! "Standup" "LOCATION" "LOCATION:Cafe")
  (sync!)
  (open-page! "Standup"))

(define (standups)
  (length (filter (lambda (o) (equal? "Standup" (calendar/store:occurrence-title o)))
            (calendar/store:events (make-plain-date 2027 3 1) (make-plain-date 2027 5 1)))))

(test "changed in two places, on a series split here: s asks before it deletes the later half, and n changes nothing"
  (split-conflicted!)
  (press! "s")
  (asks! "Taking the server's deletes the series Standup from Wednesday 24 March, changed here. Take it? (y or n) ")
  (press! "n")
  (wait-until (lambda () (equal? "" (question))))
  (check (contains? (page-text) "Changed in two places"))
  (check-equal? 2 (length (calendar/store:events (make-plain-date 2027 3 24) (make-plain-date 2027 4 1)))))

(test "changed in two places, on a series split here: s and y take the server's, and the series is whole"
  (press! "s")
  (wait-until (lambda () (not (equal? "" (question)))))
  (press! "y")
  (wait-until (lambda () (not (contains? (page-text) "Changed in two places"))))
  (sync!)
  (check-equal? 4 (standups))
  (check-equal? #t (calendar-test/sides:agreement server)))
