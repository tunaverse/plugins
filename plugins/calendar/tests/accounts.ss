#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar accounts) (calendar sync) (calendar screen)
        (calendar setup) (calendar panel) (calendar-test server) (calendar-test account) (calendar-test events) (calendar-test page)
        (processes) (buffers) (document) (views) (layout) (tables) (browse-url) (sqlite) (echo-area)
        (command-picker) (completion) (minibuffer) (codicons)
        (only (datetime) make-plain-date))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (calendar-test/server:start!))
(define password calendar-test/account:password)

(define press! calendar-test/page:press!)
(define type! calendar-test/page:type!)
(define wait-until calendar-test/page:wait-until)
(define elements calendar-test/page:elements)
(define button calendar-test/page:button)
(define click! calendar-test/page:click!)
(define said calendar-test/page:said)
(define on calendar-test/page:on)

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (text-of class)
  (let ([found (elements class)])
    (if (null? found) "" (test-user:element-text (car found)))))

(define (page) (text-of "calendar-accounts"))
(define (shows? text) (contains? (page) text))
(define (wait-to-show text) (wait-until (lambda () (shows? text))))

(define (question) (text-of "minibuffer-question"))
(define (asks! prefix) (wait-until (lambda () (contains? (question) prefix))))

(define (answer! prefix text)
  (asks! prefix)
  (type! text)
  (press! "RET"))

(define (buffer-name)
  (let ([b (views:buffer (layout:selected-view))]) (and b (buffers:name b))))

(define (command! name)
  (press! "M-x")
  (type! name)
  (press! "RET"))

(define (status)
  (let ([found (filter (lambda (e) (equal? "calendar:sync-state" (test-user:element-attribute e "data-segment")))
                 (elements "status-line-segment"))])
    (if (null? found) "" (test-user:element-text (car found)))))

(define (titles) (calendar-test/account:titles))

(define (stored-calendar name)
  (find (lambda (c) (string=? name (calendar/store:calendar-name c))) (calendar/store:calendars)))

(define (synced!)
  (wait-until (lambda () (not (calendar/sync:running?)))))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db))
  (calendar/store:refresh!))

(define (hidden-in-database name)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (let ([v (sqlite-value db (format "select hidden from calendar where name = '~a'" name))])
      (sqlite-close db)
      v)))

(define opened '())

(calendar-test/account:two-calendars! server)
;; A task, which no count of events includes.
(calendar-test/server:event! server "work" "task.ics"
  "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//T//EN\r\nBEGIN:VTODO\r\nUID:t\r\nSUMMARY:Task\r\nEND:VTODO\r\nEND:VCALENDAR\r\n")
(calendar-test/account:put! server "work" "a.ics" "Lunch" "0310")
(calendar-test/account:put! server "team" "b.ics" "Review" "0311")
(calendar/accounts:set-icloud-url! (calendar-test/server:url server "/"))

(test "start with no account: M-x calendar shows the accounts, with Add iCloud and Add another CalDAV server"
  (command! "calendar:calendar")
  (wait-until (lambda () (equal? "*calendar accounts*" (buffer-name))))
  (check (shows? "No calendar yet"))
  (check (button "Add iCloud  i"))
  (check (button "Add another CalDAV server  c"))
  (check (shows? "With an app password from your Apple account.")))

(test "with only the calendar on this computer holding an event, M-x calendar shows the week, and its bar leads to the accounts"
  (calendar-test/events:add! "Home event" (calendar-test/events:at 3 10 9 0) (calendar-test/events:at 3 10 10 0))
  (press! "q")
  (command! "calendar:calendar")
  (wait-until (lambda () (equal? "*calendar*" (buffer-name))))
  (click! (button "Add account"))
  (wait-until (lambda () (equal? "*calendar accounts*" (buffer-name))))
  (check (shows? "Calendar accounts")))

(test "add iCloud: asks the Apple ID and then an app password, and shows the calendars found with their counts"
  (press! "i")
  (answer! "Apple ID: " "robin")
  (answer! "App password for robin: " password)
  (wait-to-show "Signed in. Choose what to show:")
  (check (shows? "The server answers"))
  (check (shows? "Work"))
  (check (shows? "shared, 1 event"))
  (check (shows? "read only, 1 event"))
  (check (not (shows? password))))

(test "add iCloud: a password is in no buffer, message or history, and no key of it is kept"
  (let ([everything (map (lambda (b) (let ([doc (buffers:document b)]) (document:text doc 0 (document:length doc))))
                      (buffers:all))])
    (check (not (exists (lambda (t) (contains? t password)) everything)))))

(test "add iCloud: o opens Apple's page for app passwords"
  (tables:set! browse-url:handlers "https" (lambda (url client) (set! opened (cons url opened))))
  (press! "o")
  (wait-until (lambda () (equal? '("https://account.apple.com/account/manage") opened)))
  (set! opened '()))

(test "add iCloud: SPC turns one calendar off and RET finishes, adding the account and syncing it"
  (press! "C-n")
  (press! "SPC")
  (wait-until (lambda () (equal? "false" (test-user:element-attribute (cadr (elements "calendar-pick")) "aria-checked"))))
  (for-each
    (lambda (checked)
      (click! (find (lambda (e) (contains? (test-user:element-text e) "Toggle")) (elements "ui-button")))
      (wait-until (lambda () (equal? checked (test-user:element-attribute (cadr (elements "calendar-pick")) "aria-checked")))))
    '("true" "false"))
  (press! "RET")
  (wait-until (lambda () (= 1 (length (calendar/store:synced-accounts)))))
  (synced!)
  (check-equal? 1 (calendar/store:local-events))
  (check-equal? "iCloud" (calendar/store:account-name (car (calendar/store:synced-accounts))))
  (check (calendar/store:calendar-hidden? (stored-calendar "Team")))
  (check (not (calendar/store:calendar-hidden? (stored-calendar "Work"))))
  (check (member "Lunch" (titles)))
  (check (not (member "Review" (titles))))
  (wait-to-show "Synced "))

(test "add iCloud: a password goes into its own file, readable by you alone, and nowhere else in the data"
  (let ([account (car (calendar/store:synced-accounts))])
    (check-equal? #o600 (get-mode (calendar/accounts:password-file (calendar/store:account-id account))))
    (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
      (let ([rows (sqlite-rows db "select hosts || url || user || name || coalesce(failure, '') from account")])
        (sqlite-close db)
        (check (not (exists (lambda (row) (contains? (vector-ref row 0) password)) rows)))))))

(test "a read-only calendar of a server: D says so and nothing is removed"
  (calendar/store:set-hidden! (list (cons (calendar/store:calendar-id (stored-calendar "Team")) #f)))
  (command! "calendar:calendar")
  (press! "j")
  (type! "11 mar 2027")
  (press! "RET")
  (press! "n")
  (wait-until (lambda () (equal? "Review" (on))))
  (press! "D")
  (wait-until (lambda () (contains? (said) "Team is read-only")))
  (check (member "Review" (titles)))
  (calendar/store:set-hidden! (list (cons (calendar/store:calendar-id (stored-calendar "Team")) #t))))

(test "refresh and sync: G syncs with the server, and g draws from this computer's copy"
  (calendar-test/account:put! server "work" "c.ics" "New there" "0310")
  (press! "g")
  (test-user:settle)
  (check (not (member "New there" (titles))))
  (press! "G")
  (wait-until (lambda () (member "New there" (titles))))
  (synced!))

(test "a password stops working: the status line says sign in again, the events stay, and a click asks it"
  (calendar-test/server:password! server "new-password-here")
  (press! "G")
  (wait-until (lambda () (equal? "iCloud: sign in again" (status))))
  (check (member "Lunch" (titles)))
  (click! (car (filter (lambda (e) (equal? "calendar:sync-state" (test-user:element-attribute e "data-segment")))
                 (elements "status-line-segment"))))
  (answer! "App password for robin: " "new-password-here")
  (wait-until (lambda () (equal? "" (status))))
  (synced!))

(test "work offline: the events are read, and the status line says Offline"
  (calendar-test/server:mode! server "at PROPFIND /" "close")
  (command! "calendar:calendar")
  (press! "G")
  (wait-until (lambda () (equal? "Offline" (status))))
  (press! "j")
  (type! "10 mar 2027")
  (press! "RET")
  (wait-until (lambda () (member "Lunch" (map (lambda (e) (test-user:element-attribute e "title")) (elements "calendar-event")))))
  (calendar-test/server:mode! server "at PROPFIND /" "")
  (press! "G")
  (wait-until (lambda () (equal? "" (status))))
  (synced!))

(define (rows) (elements "calendar-list-row"))
(define (row name)
  (find (lambda (e) (contains? (test-user:element-text e) name)) (rows)))
(define (point-name)
  (let* ([v (layout:selected-view)]
         [token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) (document:node-attribute token 'name #f))))
(define (hidden? name) (calendar/store:calendar-hidden? (stored-calendar name)))

(define (to-row name)
  (do ([i 0 (+ i 1)]) ((or (= i 12) (equal? "On this computer" (point-name)))) (press! "C-p"))
  (let loop ([n 0])
    (unless (equal? name (point-name))
      (when (> n 30) (error 'accounts-test "no such row" name))
      (press! "C-n")
      (loop (+ n 1)))))

(define (mini-days) (elements "calendar-mini-day"))
(define (mini-day number)
  (find (lambda (e) (and (equal? number (test-user:element-text e)) (not (test-user:element-attribute e "data-outside"))))
    (mini-days)))

(test "the panel: h shows the small month, each account and its calendars, shared and hidden marked, and the last sync"
  (command! "calendar:calendar")
  (press! "j")
  (type! "10 mar 2027")
  (press! "RET")
  (press! "h")
  (test-user:settle)
  (wait-until (lambda () (and (row "Work") (pair? (elements "calendar-mini-grid")))))
  (check (contains? (test-user:element-text (row "Work")) "shared"))
  (check (contains? (test-user:element-text (row "Team")) "hidden"))
  (check (row "On this computer"))
  (check (contains? (text-of "calendar-panel-sync") "Synced "))
  (check (contains? (text-of "calendar-mini-title") "March 2027"))
  (check (test-user:element-attribute (mini-day "10") "data-busy"))
  (check (not (test-user:element-attribute (mini-day "11") "data-busy")))
  (check (test-user:element-attribute (mini-day "10") "data-shown")))

(test "hide or show a calendar: SPC, RET and a click each toggle it, and it is kept"
  (to-row "Work")
  (press! "SPC")
  (wait-until (lambda () (hidden? "Work")))
  (check-equal? 1 (hidden-in-database "Work"))
  (check (not (member "Lunch" (titles))))
  (wait-until (lambda () (contains? (test-user:element-text (row "Work")) "hidden")))
  (press! "RET")
  (wait-until (lambda () (not (hidden? "Work"))))
  ;; A click on a row the page has yet to draw again is dropped as stale.
  (test-user:settle)
  (click! (row "Work"))
  (wait-until (lambda () (hidden? "Work")))
  (test-user:settle)
  (click! (row "Work"))
  (wait-until (lambda () (not (hidden? "Work")))))

(test "a calendar the server does not let you write is marked read only once shown"
  (to-row "Team")
  (press! "SPC")
  (wait-until (lambda () (contains? (test-user:element-text (row "Team")) "read only")))
  (wait-until (lambda () (test-user:element-attribute (mini-day "11") "data-busy"))))

(test "show only one: = on a calendar hides the others, and = again shows all"
  (to-row "Work")
  (press! "=")
  (wait-until (lambda () (and (hidden? "On this computer") (hidden? "Team") (not (hidden? "Work")))))
  (press! "=")
  (wait-until (lambda () (and (not (hidden? "On this computer")) (not (hidden? "Team")) (not (hidden? "Work"))))))

(test "colour: it starts as the server's, the nearest of the theme's, and # offers the colours with their squares"
  (check-equal? "orange" (calendar/store:calendar-color (stored-calendar "Work")))
  (to-row "Work")
  (press! "#")
  (wait-until (lambda () (= 6 (length (elements "calendar-color-choice")))))
  (check (equal? "true" (test-user:element-attribute
                          (find (lambda (e) (contains? (test-user:element-text e) "orange")) (elements "calendar-color-choice"))
                          "aria-current")))
  (press! "C-n")
  (press! "RET")
  (wait-until (lambda () (equal? "pink" (calendar/store:calendar-color (stored-calendar "Work")))))
  (wait-until (lambda () (null? (elements "calendar-color-choice"))))
  (press! "#")
  (wait-until (lambda () (= 6 (length (elements "calendar-color-choice")))))
  (press! "C-g")
  (wait-until (lambda () (null? (elements "calendar-color-choice")))))

(test "jump from the small month: ‹ › turn it, and a click on a day shows that day's week"
  (for-each (lambda (label month)
              (click! (find (lambda (e) (equal? label (test-user:element-attribute e "aria-label"))) (elements "calendar-arrow")))
              (wait-until (lambda () (contains? (text-of "calendar-mini-title") month)))
              (test-user:settle))
    '("Previous month" "Previous month" "Next month" "Next month" "Next month")
    '("February 2027" "January 2027" "February 2027" "March 2027" "April 2027"))
  (click! (mini-day "14"))
  (wait-until (lambda () (equal? "*calendar*" (buffer-name))))
  (wait-until (lambda () (contains? (text-of "calendar-long") "12 – 18 April 2027")))
  (check-equal? (make-plain-date 2027 4 14) (calendar/screen:date (layout:selected-view))))


(define (event! name . lines)
  (calendar-test/server:event! server "work" name
    (apply string-append "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//T//EN\r\n"
      (append (map (lambda (l) (string-append l "\r\n")) lines) (list "END:VCALENDAR\r\n")))))

(define (timed uid start end . more)
  (append (list "BEGIN:VEVENT" (string-append "UID:" uid) "DTSTAMP:20270101T000000Z" start end) more (list "END:VEVENT")))

(define (go! date)
  (command! "calendar:calendar")
  (press! "j")
  (type! date)
  (press! "RET"))

(test "follow its link or place: RET or a click on an address in Where or Notes opens it"
  (apply event! "l.ics" (timed "l" "DTSTART:20270421T120000Z" "DTEND:20270421T130000Z" "SUMMARY:Call"
                          "LOCATION:https://meet.example/abc" "DESCRIPTION:Notes at https://docs.example/x.\\nBye"))
  (go! "21 apr 2027")
  (press! "G")
  (wait-until (lambda () (equal? "Call" (on))))
  (press! "o")
  (wait-until (lambda () (equal? "*event Call*" (buffer-name))))
  (let ([links (elements "calendar-link")])
    (check-equal? '("https://meet.example/abc" "https://docs.example/x") (map test-user:element-text links))
    (click! (car links))
    (wait-until (lambda () (equal? '("https://meet.example/abc") opened))))
  (check-equal? "*event Call*" (buffer-name))
  (set! opened '())
  (let* ([v (layout:selected-view)] [doc (buffers:document (views:buffer v))])
    (views:set-point! v
      (let loop ([p 0])
        (let ([token (document:token doc p)])
          (if (and (document:node? token) (document:node-attribute token 'url #f)) p (loop (+ p 1)))))))
  (press! "RET")
  (wait-until (lambda () (equal? '("https://meet.example/abc") opened))))

(define (messages)
  (let* ([b (buffers:find "*Messages*")] [doc (buffers:document b)])
    (document:text doc 0 (document:length doc))))

(define (occurrences-of part)
  (let loop ([text (messages)] [n 0] [from 0])
    (cond [(> (+ from (string-length part)) (string-length text)) n]
          [(string=? part (substring text from (+ from (string-length part)))) (loop text (+ n 1) (+ from 1))]
          [else (loop text n (+ from 1))])))

(test "events in zones: an event of another zone says both times, and a zone no computer knows is said once"
  (press! "q")
  (apply event! "z.ics" (timed "z" "DTSTART;TZID=Europe/Oslo:20270505T150000" "DTEND;TZID=Europe/Oslo:20270505T163000"
                          "SUMMARY:Oslo talk"))
  (apply event! "y.ics"
    (append (list "BEGIN:VTIMEZONE" "TZID:Made/Up" "BEGIN:STANDARD" "DTSTART:19700101T000000" "TZOFFSETFROM:+0300"
                  "TZOFFSETTO:+0300" "END:STANDARD" "END:VTIMEZONE")
      (timed "y" "DTSTART;TZID=Made/Up:20270506T120000" "DTEND;TZID=Made/Up:20270506T130000" "SUMMARY:Far away")))
  (go! "5 may 2027")
  (press! "G")
  (wait-until (lambda () (equal? "Oslo talk" (on))))
  (press! "o")
  (wait-until (lambda () (contains? (text-of "calendar-page-when") "14:00–15:30, 15:00–16:30 in Oslo")))
  (press! "q")
  (go! "6 may 2027")
  (wait-until (lambda () (equal? "Far away" (on))))
  (check-equal? 600 (calendar-test/page:at-point 'start))
  (wait-until (lambda () (= 1 (occurrences-of "no time zone Made/Up; its events are read by the offset they carry"))))
  (press! "f")
  (press! "b")
  (check-equal? 1 (occurrences-of "no time zone Made/Up")))

(test "a zone no computer knows and the event does not define is read as this computer's time, and said so"
  (apply event! "x.ics" (timed "x" "DTSTART;TZID=No/Where:20270507T120000" "DTEND;TZID=No/Where:20270507T130000"
                          "SUMMARY:Nowhere"))
  (go! "7 may 2027")
  (press! "G")
  (wait-until (lambda () (equal? "Nowhere" (on))))
  (check-equal? 720 (calendar-test/page:at-point 'start))
  (wait-until (lambda () (= 1 (occurrences-of "no time zone No/Where; its events are read as this computer's time")))))

(test "a title or a calendar's name with markup or control characters shows as its own text, on one line"
  (apply event! "h.ics" (timed "h" "DTSTART:20270601T120000Z" "DTEND:20270601T130000Z"
                          "SUMMARY:<img src=x onerror=alert(1)>\\n‮evil" "LOCATION:<script>"))
  (calendar-test/server:calendar! server "work" "name=%3Cb%3EWork%3C%2Fb%3E%0A" "color=%23FF9500FF" "shared=1")
  (go! "1 jun 2027")
  (press! "G")
  (wait-until (lambda () (equal? "<img src=x onerror=alert(1)>  evil" (on))))
  (check (null? (test-user:elements-with (test-user:screen) "onerror")))
  (press! "o")
  (wait-until (lambda () (contains? (text-of "calendar-page-title") "<img src=x onerror=alert(1)>  evil")))
  (check (contains? (text-of "calendar-page") "<b>Work</b>"))
  (press! "q")
  (calendar-test/server:calendar! server "work" "name=Work" "color=%23FF9500FF" "shared=1"))

(test "add an account later: A asks which kind, and C-g leaves no account"
  (command! "calendar:accounts")
  (wait-until (lambda () (equal? "*calendar accounts*" (buffer-name))))
  (press! "A")
  (wait-until (lambda () (contains? (question) "Add: ")))
  (press! "c")
  (asks! "Address: ")
  (press! "C-g")
  (wait-until (lambda () (not (calendar/setup:busy?))))
  (check-equal? 1 (length (calendar/store:synced-accounts))))

(test "add another CalDAV server: it looks at the address's domain, and asks the server's URL only when that fails"
  (calendar-test/server:user! server "robin@nowhere.invalid")
  (press! "c")
  (answer! "Address: " "robin@nowhere.invalid")
  (answer! "Password for robin@nowhere.invalid: " "new-password-here")
  (test-user:settle)
  (asks! "Server URL: ")
  (check (shows? "No network? The server cannot be reached (nowhere.invalid)"))
  (type! (calendar-test/server:url server "/"))
  (press! "RET")
  (wait-to-show "Signed in. Choose what to show:")
  (press! "RET")
  (wait-until (lambda () (= 2 (length (calendar/store:synced-accounts)))))
  (synced!)
  (check-equal? "robin@nowhere.invalid" (calendar/store:account-name (cadr (calendar/store:synced-accounts)))))

(test "add a server: a refused password keeps what was typed, says why, and R asks it again"
  (calendar-test/server:user! server "sam@nowhere.invalid")
  (press! "c")
  (answer! "Address: " "sam@nowhere.invalid")
  (answer! "Password for sam@nowhere.invalid: " "wrong-password")
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (wait-to-show "The server refused the password")
  (check (shows? "sam@nowhere.invalid"))
  (press! "R")
  (answer! "Password for sam@nowhere.invalid: " "new-password-here")
  (wait-to-show "Signed in. Choose what to show:")
  (press! "C-g")
  (wait-until (lambda () (not (calendar/setup:busy?))))
  (check-equal? 2 (length (calendar/store:synced-accounts))))

(test "add a server: a redirect to a host the password may not go to asks first, and n adds nothing"
  (calendar-test/server:mode! server "at PROPFIND /dav/principals/" "redirect https://elsewhere.example/")
  (calendar-test/server:user! server "kim@nowhere.invalid")
  (press! "c")
  (answer! "Address: " "kim@nowhere.invalid")
  (answer! "Password for kim@nowhere.invalid: " "new-password-here")
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (asks! "Send your password to elsewhere.example? ")
  (press! "n")
  (wait-to-show "nothing was added")
  (press! "C-g")
  (wait-until (lambda () (not (calendar/setup:busy?))))
  (calendar-test/server:mode! server "at PROPFIND /dav/principals/" "")
  (check-equal? 2 (length (calendar/store:synced-accounts))))

(define website (calendar-test/server:start!))

(calendar/accounts:set-domain-url!
  (lambda (domain)
    (if (string=? domain "home.invalid") (calendar-test/server:url website "/") (calendar/caldav:server-url domain))))

(define (cancel!)
  (press! "C-g")
  (wait-until (lambda () (not (calendar/setup:busy?)))))

(define (accounts!)
  (command! "calendar:accounts")
  (wait-until (lambda () (equal? "*calendar accounts*" (buffer-name)))))

(define (two-accounts!)
  (check-equal? 2 (length (calendar/store:synced-accounts))))

(test "an account you have already is refused, and R begins again from the first question"
  (accounts!)
  (calendar-test/server:user! server "robin@nowhere.invalid")
  (press! "c")
  (answer! "Address: " "robin@nowhere.invalid")
  (answer! "Password for robin@nowhere.invalid: " "new-password-here")
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (wait-to-show "You have that account already")
  (check (shows? "Try again  R"))
  (press! "R")
  (asks! "Address: ")
  (cancel!)
  (two-accounts!))

(test "an Apple ID that cannot be one is refused, and R asks the Apple ID again"
  (press! "i")
  (answer! "Apple ID: " "a:b")
  (wait-to-show "That is no Apple ID")
  (press! "R")
  (asks! "Apple ID: ")
  (cancel!))

(test "a server URL that does not answer: R tries again without the password, and u asks another address"
  (calendar-test/server:user! server "lee@nowhere.invalid")
  (press! "c")
  (answer! "Address: " "lee@nowhere.invalid")
  (answer! "Password for lee@nowhere.invalid: " "new-password-here")
  (answer! "Server URL: " "http://127.0.0.1:1/")
  (wait-to-show "No network? The server cannot be reached (127.0.0.1:1)")
  (check (shows? "Try again  R"))
  (check (button "Server URL…  u"))
  (press! "R")
  (wait-to-show "Try again  R")
  (test-user:settle)
  (check-equal? "" (question))
  (press! "u")
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (wait-to-show "Signed in. Choose what to show:")
  (cancel!)
  (two-accounts!))

(test "Apple's refusal of a password names Apple, and keeps the button to Apple's page"
  (calendar-test/server:user! server "pat")
  (press! "i")
  (answer! "Apple ID: " "pat")
  (answer! "App password for pat: " "my-apple-password")
  (wait-to-show "Apple refused the password. It takes an app password made on Apple's page")
  (check (button "Open that page  o"))
  (check (shows? "Password again  R"))
  (cancel!))

(define (from-home!)
  (press! "c")
  (answer! "Address: " "dee@home.invalid")
  (answer! "Password for dee@home.invalid: " "new-password-here"))

(define (to-the-server!)
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (wait-to-show "Signed in. Choose what to show:")
  (cancel!)
  (two-accounts!))

(test "the site of your address refuses the password: u asks the calendar server's URL"
  (calendar-test/server:user! server "dee@home.invalid")
  (from-home!)
  (wait-to-show "The server refused the password")
  (check (shows? "Password again  R"))
  (click! (button "Server URL…  u"))
  ;; The refused password is not kept.
  (answer! "Server URL: " (calendar-test/server:url server "/"))
  (answer! "Password for dee@home.invalid: " "new-password-here")
  (wait-to-show "Signed in. Choose what to show:")
  (cancel!)
  (two-accounts!))

(test "the site of your address sends elsewhere: n is followed by the question of the server's URL"
  (calendar-test/server:mode! website "at PROPFIND /.well-known" "redirect https://elsewhere.example/")
  (from-home!)
  (asks! "Send your password to elsewhere.example? ")
  (press! "n")
  (wait-to-show "The password does not go to elsewhere.example")
  (to-the-server!))

(test "the site of your address sends to plain HTTP: the server's URL is asked"
  (calendar-test/server:mode! website "at PROPFIND /.well-known" "redirect http://elsewhere.example/")
  (from-home!)
  (wait-to-show "the password goes over HTTPS only")
  (to-the-server!))

(test "RET on an account that is offline shows the calendar and asks no password"
  (calendar-test/server:user! server "robin")
  (calendar-test/server:mode! server "at PROPFIND /" "close")
  (press! "G")
  (wait-until (lambda () (equal? "Offline" (status))))
  (synced!)
  (accounts!)
  (press! "RET")
  (test-user:settle)
  (check-equal? "" (question))
  (wait-until (lambda () (equal? "*calendar*" (buffer-name))))
  (calendar-test/server:mode! server "at PROPFIND /" "")
  (press! "G")
  ;; The other account keeps the status line: this server has one user at a time.
  (wait-until (lambda () (not (equal? "Offline" (status)))))
  (synced!))

(test "g draws the accounts screen and the panel again from this computer's copy"
  (accounts!)
  (sql! "update account set name = 'Renamed' where name = 'iCloud'")
  (press! "g")
  (wait-to-show "Renamed")
  (command! "calendar:calendar")
  (press! "h")
  (wait-until (lambda () (row "Work")))
  (sql! "update account set name = 'Renamed again' where name = 'Renamed'")
  (press! "g")
  (wait-until (lambda () (contains? (text-of "calendar-panel") "Renamed again")))
  (sql! "update account set name = 'iCloud' where name = 'Renamed again'")
  (press! "g")
  (accounts!))

(test "remove an account: D asks with the count of its events, and takes them and the password from this computer"
  (calendar-test/server:user! server "robin")
  (let* ([account (car (calendar/store:synced-accounts))]
         [file (calendar/accounts:password-file (calendar/store:account-id account))])
    (click! (car (filter (lambda (e) (equal? "Remove…  D" (test-user:element-text e))) (elements "ui-button"))))
    (wait-until (lambda () (contains? (question) "Remove iCloud and its ")))
    (check (contains? (question) "events from this computer? The server keeps them."))
    (calendar-test/server:clear-log! server)
    (press! "y")
    (wait-until (lambda () (= 1 (length (calendar/store:synced-accounts)))))
    (check (not (file-exists? file)))
    (check (not (exists (lambda (line) (contains? line "DELETE")) (calendar-test/server:requests server))))))

(test "a password reaches no buffer or message at any time"
  (let ([everything (map (lambda (b) (let ([doc (buffers:document b)]) (document:text doc 0 (document:length doc))))
                      (buffers:all))])
    (check (not (exists (lambda (t) (or (contains? t password) (contains? t "new-password-here") (contains? t "wrong-password")))
                  everything)))))
