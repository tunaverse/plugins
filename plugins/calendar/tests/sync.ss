#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar accounts) (calendar sync) (calendar screen)
        (calendar-test server) (calendar-test account)
        (processes) (only (store) try-lock-file! unlock! lock-mode) (plugins) (sqlite) (buffers) (document) (echo-area)
        (only (datetime) make-plain-date))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(define server (calendar-test/server:start!))

(define put! calendar-test/account:put!)
(define sync! calendar-test/account:sync!)
(define titles calendar-test/account:titles)

(define (methods) (calendar-test/server:methods server))
(define (requests) (calendar-test/server:requests server))

(define (said? message)
  (let* ([b (buffers:find "*Messages*")] [doc (buffers:document b)])
    (contains? (document:text doc 0 (document:length doc)) message)))

(define (times message)
  (let* ([b (buffers:find "*Messages*")] [doc (buffers:document b)] [text (document:text doc 0 (document:length doc))])
    (let loop ([from 0] [n 0])
      (cond [(> (+ from (string-length message)) (string-length text)) n]
            [(string=? message (substring text from (+ from (string-length message)))) (loop (+ from 1) (+ n 1))]
            [else (loop (+ from 1) n)]))))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (count-requests part) (length (filter (lambda (line) (contains? line part)) (requests))))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db))
  (calendar/store:refresh!))

(define (the-account) (car (calendar/store:synced-accounts)))
(define (the-state) (calendar/sync:state (calendar/store:account-id (the-account))))

(define (calendar-named name)
  (find (lambda (c) (string=? name (calendar/store:calendar-name c))) (calendar/store:calendars)))

(calendar/store:open!)
(calendar-test/account:two-calendars! server)
(put! server "work" "a.ics" "Lunch" "0310")
(put! server "team" "b.ics" "Review" "0311")
(define account (calendar-test/account:add! server))

(test "a first sync pulls every calendar's events, with its name and colour"
  (sync!)
  (check-equal? '("Lunch" "Review") (titles))
  (check-equal? #f (the-state))
  (check (integer? (calendar/store:account-synced (the-account))))
  (check-equal? "orange" (calendar/store:calendar-color (calendar-named "Work")))
  (check (calendar/sync:shared? (calendar/store:calendar-url (calendar-named "Work")))))

(test "a later sync asks what changed and fetches only that"
  (calendar-test/server:clear-log! server)
  (sync!)
  (check-equal? 0 (count-requests "#multiget"))
  (put! server "work" "a.ics" "Lunch with Ana" "0310")
  (put! server "work" "c.ics" "Walk" "0312")
  (calendar-test/server:gone! server "team" "b.ics")
  (calendar-test/server:clear-log! server)
  (sync!)
  (check-equal? 1 (count-requests "#multiget"))
  (check-equal? '("Lunch with Ana" "Walk") (titles)))

(test "a token the server refuses is answered by listing everything again"
  (calendar-test/server:mode! server "refuse-token" "1")
  (put! server "team" "d.ics" "Retro" "0313")
  (sync!)
  (check-equal? '("Lunch with Ana" "Walk" "Retro") (titles))
  (calendar-test/server:mode! server "refuse-token" ""))

(test "a server that answers a token with nothing is listed in full once a day, and after the clock is set back"
  (calendar-test/server:mode! server "no-changes" "1")
  (put! server "work" "e.ics" "Quiet" "0314")
  (sync!)
  (check (not (member "Quiet" (titles))))
  (sql! "update calendar set listed = listed - 90000")
  (sync!)
  (check (member "Quiet" (titles)))
  (put! server "work" "f.ics" "Back" "0315")
  (sql! "update calendar set listed = listed + 10000000")
  (sync!)
  (check (member "Back" (titles)))
  (calendar-test/server:mode! server "no-changes" ""))

(test "a truncated report goes on from the token it gave"
  (calendar-test/server:mode! server "truncate" "2")
  (do ([i 0 (+ i 1)]) ((= i 5))
    (put! server "work" (format "t~a.ics" i) (format "Part ~a" i) (format "040~a" (+ i 1))))
  (sync!)
  (check-equal? 5 (length (filter (lambda (t) (contains? t "Part ")) (titles))))
  (calendar-test/server:mode! server "truncate" ""))

(test "what a multiget leaves out is fetched one by one"
  (calendar-test/server:mode! server "multiget-forgets" "1")
  (calendar-test/server:clear-log! server)
  (put! server "work" "g.ics" "Alone" "0501")
  (sync!)
  (check (member "Alone" (titles)))
  (check-equal? 1 (count-requests "GET /dav/calendars/robin/work/g.ics"))
  (calendar-test/server:mode! server "multiget-forgets" ""))

(test "a server with no sync tokens is listed in full every time"
  (calendar-test/server:mode! server "no-sync" "1")
  (put! server "work" "h.ics" "Listed" "0502")
  (sync!)
  (check (member "Listed" (titles)))
  (calendar-test/server:gone! server "work" "h.ics")
  (calendar-test/server:clear-log! server)
  (sync!)
  (check (not (member "Listed" (titles))))
  (check-equal? 0 (count-requests "REPORT /dav/calendars/robin/work/ auth none"))
  (calendar-test/server:mode! server "no-sync" ""))

;; The server's events, as the store should hold them.
(define here '("Alone" "Back" "Lunch with Ana" "Part 0" "Part 1" "Part 2" "Part 3" "Part 4" "Quiet" "Retro" "Walk"))

(define (sorted) (list-sort string<? (titles)))
(define failed 0)

(test "a cut at each request of a sync, before an answer or in it, ends the same when run again"
  (sync!)
  (check-equal? here (sorted))
  (for-each
    (lambda (where)
      (do ([n 1 (+ n 1)]) ((> n 12))
        (put! server "work" "cut.ics" (format "Cut ~a ~a" n where) "0601")
        (put! server "work" "gone.ics" "Going" "0602")
        (calendar-test/server:clear-log! server)
        (calendar-test/server:mode! server "cut" (format "~a:~a" n where))
        (sync!)
        (when (the-state) (set! failed (+ failed 1)))
        (calendar-test/server:mode! server "cut" "")
        (sync!)
        (check-equal? #f (the-state))
        (check (member (format "Cut ~a ~a" n where) (titles)))
        (check (member "Going" (titles)))
        (calendar-test/server:gone! server "work" "gone.ics")
        (sync!)
        (check (not (member "Going" (titles))))))
    '("before" "mid"))
  (check (> failed 8))
  (calendar-test/server:gone! server "work" "cut.ics")
  (sync!)
  (check-equal? here (sorted)))

(test "a text that is no calendar is skipped and said once, and the rest is kept"
  (calendar-test/server:event! server "work" "junk.ics" "this is no calendar\r\n")
  (put! server "work" "i.ics" "Kept" "0603")
  (sync!)
  (check (member "Kept" (titles)))
  (check-equal? #f (the-state))
  (check (said? "Work: junk.ics is no calendar text, so it is skipped"))
  (calendar-test/server:gone! server "work" "junk.ics")
  (calendar-test/server:gone! server "work" "i.ics")
  (sync!))

(test "a calendar the server no longer has goes, with its events"
  (calendar-test/server:calendar! server "team" "gone=1")
  (sync!)
  (check-equal? #f (calendar-named "Team"))
  (check (not (member "Retro" (titles))))
  (calendar-test/server:calendar! server "team" "name=Team" "writable=0")
  (put! server "team" "d.ics" "Retro" "0313")
  (sync!)
  (check (member "Retro" (titles))))

(define (timed!)
  "Runs a sync as the timer does, and waits for it to end."
  (calendar/sync:run!)
  (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?)))))

(define (restore-work!)
  (calendar-test/server:calendar! server "work" "name=Work" "color=%23FF9500FF" "shared=1"))

(test "a calendar that fails does not stop the others, and its failure is said"
  (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/work/" "status 502")
  (put! server "team" "j.ics" "Past the broken one" "0701")
  (timed!)
  (check (member "Past the broken one" (titles)))
  (check-equal? "Work: the server answered with an error (502)" (the-state))
  (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/work/" "")
  (calendar-test/server:gone! server "team" "j.ics")
  (timed!)
  (check-equal? #f (the-state)))

(test "a calendar the server no longer has goes at the next timed sync, and the others sync on"
  (calendar-test/server:calendar! server "work" "gone=1")
  (put! server "team" "k.ics" "Team goes on" "0702")
  (timed!)
  (check (member "Team goes on" (titles)))
  (check (not (member "Walk" (titles))))
  (check-equal? #f (calendar-named "Work"))
  (check-equal? #f (the-state))
  (restore-work!)
  (put! server "work" "a.ics" "Lunch with Ana" "0310")
  (put! server "work" "c.ics" "Walk" "0312")
  (calendar-test/server:gone! server "team" "k.ics")
  (sync!)
  (check (member "Walk" (titles))))

(test "an event the server will not give is skipped and said, and the rest arrive"
  (calendar-test/server:mode! server "multiget-forgets" "1")
  (calendar-test/server:mode! server "at GET /dav/calendars/robin/work/bad.ics" "status 403")
  (put! server "work" "bad.ics" "Forbidden" "0703")
  (put! server "work" "good.ics" "Allowed" "0704")
  (put! server "team" "l.ics" "Later calendar" "0705")
  (timed!)
  (check (member "Allowed" (titles)))
  (check (member "Later calendar" (titles)))
  (check (not (member "Forbidden" (titles))))
  (check-equal? #f (the-state))
  (check (said? "Work: bad.ics could not be fetched: the server answered with an error (403), so it is skipped"))
  (calendar-test/server:mode! server "multiget-forgets" "")
  (calendar-test/server:mode! server "at GET /dav/calendars/robin/work/bad.ics" "")
  (for-each (lambda (name) (calendar-test/server:gone! server "work" name)) '("bad.ics" "good.ics"))
  (calendar-test/server:gone! server "team" "l.ics")
  (sync!))

(test "a calendar the server has moved to another folder keeps its events, with sync tokens or without"
  (for-each
    (lambda (tokens)
      (calendar-test/server:mode! server "no-sync" tokens)
      (sync!)
      (calendar-test/server:mode! server "moved" "work>moved")
      (put! server "work" "m.ics" "In the new folder" "0706")
      (timed!)
      (check (member "Walk" (titles)))
      (check (member "In the new folder" (titles)))
      (check-equal? #f (the-state))
      (calendar-test/server:mode! server "moved" "")
      (calendar-test/server:gone! server "work" "m.ics")
      (timed!)
      (check (not (member "In the new folder" (titles)))))
    '("" "1"))
  (calendar-test/server:mode! server "no-sync" "")
  (sync!))

(test "a server that asks to wait is left alone by timed syncs, and tried by G"
  (calendar-test/server:mode! server "at PROPFIND /" "status 429")
  (sync!)
  (check-equal? "the server asks to wait (120 seconds)" (the-state))
  (calendar-test/server:mode! server "at PROPFIND /" "")
  (calendar-test/server:clear-log! server)
  (timed!)
  (check-equal? '() (requests))
  (sync!)
  (check-equal? #f (the-state)))

(test "a password another Tuna was given is taken up by a timed sync"
  (calendar-test/server:password! server "a-new-password-altogether")
  (sync!)
  (check-equal? 'sign-in (the-state))
  ;; What the other Tuna does: keeps the password and clears the failure.
  (calendar/accounts:set-password! (the-account) "a-new-password-altogether")
  (sql! "update account set failure = null")
  (timed!)
  (check-equal? #f (the-state))
  (calendar-test/server:password! server calendar-test/account:password)
  (calendar/accounts:set-password! (the-account) calendar-test/account:password)
  (sync!))

(test "a calendar's events are counted without its tasks"
  (let ([count (lambda () (hashtable-ref (calendar/store:resource-counts) (calendar/store:calendar-id (calendar-named "Work")) 0))])
    (let ([before (count)])
      (calendar-test/server:event! server "work" "task.ics"
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//T//EN\r\nBEGIN:VTODO\r\nUID:t\r\nSUMMARY:Task\r\nEND:VTODO\r\nEND:VCALENDAR\r\n")
      (sync!)
      (check-equal? before (count))
      (calendar-test/server:gone! server "work" "task.ics")
      (sync!))))

(define (data-of title)
  (let ([o (find (lambda (o) (string=? title (calendar/store:occurrence-title o)))
             (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1)))])
    (and o (calendar/store:data (car (calendar/store:occurrence-ref o))))))

(test "an event whose title holds the password arrives unchanged and is kept byte for byte"
  (let* ([title (string-append "say " calendar-test/account:password)]
         [data (calendar-test/feed:event "s" title "20270710T120000Z" "20270710T130000Z"
                 (string-append "DESCRIPTION:" calendar-test/account:password " cm9iaW46Y29ycmVjdC1ob3JzZS1iYXR0ZXJ5"))])
    (calendar-test/server:event! server "work" "secret.ics" data)
    (sync!)
    (check (member title (titles)))
    ;; The store keeps line ends as LF.
    (check (equal? (string->utf8 (list->string (remv #\return (string->list data)))) (data-of title))))
  (calendar-test/server:gone! server "work" "secret.ics")
  (sync!))

(test "a message that would repeat the password says it without it"
  (calendar-test/server:event! server "work" (string-append calendar-test/account:password ".ics") "this is no calendar\r\n")
  (calendar-test/server:calendar! server "team" (string-append "name=" calendar-test/account:password) "writable=0")
  (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/team/" "status 500")
  (sync!)
  (check-equal? "***: the server answered with an error (500)" (the-state))
  (check (said? "Work: ***.ics is no calendar text, so it is skipped"))
  (check (not (said? calendar-test/account:password)))
  (check-equal? calendar-test/account:password
    (calendar/store:calendar-name (find (lambda (c) (not (calendar/store:calendar-server-writable? c))) (calendar/store:calendars))))
  (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/team/" "")
  (calendar-test/server:calendar! server "team" "name=Team" "writable=0")
  (calendar-test/server:gone! server "work" (string-append calendar-test/account:password ".ics"))
  (sync!))

(test "a read-only calendar of a server takes no change, and a writable one is the default"
  (let* ([work (calendar-named "Work")]
         [team (calendar-named "Team")]
         [o (find (lambda (o) (string=? "Retro" (calendar/store:occurrence-title o)))
              (calendar/store:events (make-plain-date 2027 3 1) (make-plain-date 2027 4 1)))]
         [id (car (calendar/store:occurrence-ref o))]
         [data (calendar/store:data id)])
    (check (calendar/store:calendar-writable? work))
    (check (not (calendar/store:calendar-writable? team)))
    (check-equal? "Team is read-only" (calendar/store:read-only-text team))
    (for-each (lambda (change)
                (check (guard (c [(not (warning-only? c)) #t]) (change) #f)))
      (list (lambda () (calendar/store:remove! id data))
            (lambda () (calendar/store:change! id data data))
            (lambda () (calendar/store:add! (calendar/store:calendar-id team) data))))
    (check-equal? "Work" (calendar/store:calendar-name (calendar/store:default-calendar)))))

(test "reading sends no request that changes the server"
  (check (for-all (lambda (m) (member m '("OPTIONS" "PROPFIND" "REPORT" "GET"))) (methods))))

(test "a password that stops working is not tried again unasked, the events stay, and G tries"
  (calendar-test/server:password! server "changed-elsewhere")
  (sync!)
  (check-equal? 'sign-in (the-state))
  (check (member "Walk" (titles)))
  (calendar-test/server:clear-log! server)
  (calendar/sync:run!)
  (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?))))
  (check-equal? '() (requests))
  (calendar-test/server:password! server calendar-test/account:password)
  (sync!)
  (check-equal? #f (the-state)))

(test "offline, the events are read from this computer and the state says so"
  (let ([url (calendar/store:account-url (the-account))]
        [calendars (map (lambda (c) (cons (calendar/store:calendar-id c) (calendar/store:calendar-url c))) (calendar/store:calendars))])
    (sql! "update account set url = replace(url, url, 'http://127.0.0.1:1/'), hosts = '127.0.0.1:1' where kind = 'caldav'")
    (sql! "update calendar set url = 'http://127.0.0.1:1/c/' where url <> ''")
    (sync!)
    (check-equal? 'offline (the-state))
    (check (member "Walk" (titles)))
    (sql! (format "update account set url = '~a', hosts = '~a' where kind = 'caldav'" url (calendar-test/server:host server)))
    (for-each (lambda (c) (sql! (format "update calendar set url = '~a', token = '' where id = ~a" (cdr c) (car c)))) calendars)
    (sync!)
    (check-equal? #f (the-state))
    (check (member "Walk" (titles)))))

(test "a run that fails says so once, and again only when its message changes"
  (let ([text "Home: Work: the server answered with an error (500)"])
    (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/work/" "status 500")
    (sync!)
    (sync!)
    (check-equal? 1 (times text))
    (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/work/" "status 418")
    (sync!)
    (check-equal? 1 (times "Home: Work: the server answered with an error (418)"))
    (calendar-test/server:mode! server "at REPORT /dav/calendars/robin/work/" "")
    (sync!)
    (check-equal? #f (the-state))))

(test "a server that says the password back as it refuses it puts it in no message or database"
  (calendar-test/server:mode! server "echo" calendar-test/account:password)
  (calendar-test/server:password! server "another-password-here")
  (sync!)
  (check-equal? 'sign-in (the-state))
  (check (not (said? calendar-test/account:password)))
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (let ([rows (sqlite-rows db "select coalesce(failure, '') || name || url from account")])
      (sqlite-close db)
      (check (not (exists (lambda (row) (contains? (vector-ref row 0) calendar-test/account:password)) rows)))))
  (calendar-test/server:mode! server "echo" "")
  (calendar-test/server:password! server calendar-test/account:password)
  (sync!)
  (check-equal? #f (the-state)))

(test "another Tuna that is syncing is left to it, which G says"
  (let ([lock (try-lock-file! (string-append (plugins:data-folder) "/calendar/sync.lock") (lock-mode exclusive))])
    (calendar-test/server:clear-log! server)
    (sync!)
    (check (said? "Another Tuna is syncing the calendars"))
    (check-equal? '() (requests))
    (unlock! lock)))

(test "a removed account takes its events and password from this computer, and asks the server nothing"
  (let ([file (calendar/accounts:password-file (calendar/store:account-id (the-account)))])
    (check (file-exists? file))
    (check-equal? #o600 (get-mode file))
    (calendar-test/server:clear-log! server)
    (calendar/accounts:remove! (the-account))
    (check (not (file-exists? file)))
    (check-equal? '() (titles))
    (check-equal? '() (calendar/store:synced-accounts))
    (check-equal? '() (requests))))
