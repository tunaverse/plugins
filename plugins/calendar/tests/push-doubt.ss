#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar sync)
        (calendar-test server) (calendar-test account) (calendar-test sides) (processes))

(putenv "TZ" "Europe/London")

(unless (processes:program-path "python3") (test-runner:skip-file "python3 not installed"))

(calendar-test/sides:start!)

(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

(define server (calendar-test/sides:server))
(define sync! calendar-test/sides:sync!)
(define fresh! calendar-test/sides:fresh!)
(define with-sent! calendar-test/sides:with-sent!)
(define make! calendar-test/sides:make!)
(define rename! calendar-test/sides:rename!)
(define delete! calendar-test/sides:delete!)
(define titles calendar-test/sides:titles)
(define id calendar-test/sides:id)
(define state calendar-test/sides:state)
(define mode! calendar-test/sides:mode!)
(define clear! calendar-test/sides:clear!)
(define writes calendar-test/sides:writes)
(define count-of calendar-test/sides:count-of)
(define said? calendar-test/sides:said?)
(define contains? calendar-test/sides:contains?)
(define server-titles calendar-test/sides:server-titles)
(define (agree!) (check-equal? #t (calendar-test/sides:agreement server)))

(define (held-run! between)
  "Runs a sync, calling BETWEEN while the server holds the request the hold mode names."
  (calendar/sync:run-now!)
  (test-runner:wait-until (lambda () (test-user:settle) (calendar-test/server:held? server)))
  (between)
  (calendar-test/server:release! server)
  (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?)))))

(define (only-text) (calendar-test/sides:server-text server (car (calendar-test/sides:names server))))

(define (only-name) (vector-ref (car (calendar-test/sides:rows)) 0))

(define (change-there! name line)
  (let ([at (car (calendar-test/sides:names server))])
    (calendar-test/server:event! server "work" at (calendar-test/sides:with-line (only-text) name line))))

(test "a first send that arrives late, after the event was changed, is not taken as the change"
  (fresh!)
  (make! "Lunch" 3 10 12)
  (let ([first (utf8->string (calendar-test/sides:data "Lunch"))] [name (only-name)])
    (mode! "cut" "PUT:down-before")
    (sync!)
    (mode! "cut" "")
    (calendar-test/server:up! server)
    (rename! "Lunch" "Dinner")
    (mode! "hold" "PUT /work/")
    (held-run! (lambda () (calendar-test/server:event! server "work" name first))))
  (sync!)
  (check-equal? '("Dinner") (titles))
  (check-equal? '("Lunch") (server-titles))
  (check-equal? 'conflict (state "Dinner")))

(test "a server that keeps an earlier send under its own name is not read as holding the change"
  (fresh!)
  (mode! "rename" "1")
  (make! "Lunch" 3 10 12)
  (let ([first (utf8->string (calendar-test/sides:data "Lunch"))] [name (only-name)])
    (mode! "cut" "PUT:down-before")
    (sync!)
    (mode! "cut" "")
    (calendar-test/server:up! server)
    (rename! "Lunch" "Dinner")
    (mode! "hold" "PUT /work/")
    (held-run! (lambda () (calendar-test/server:event! server "work" (string-append "srv-" name) first))))
  (sync!)
  (check-equal? '("Dinner") (titles))
  (check-equal? '("Lunch") (server-titles))
  (check-equal? 'conflict (state "Dinner"))
  (mode! "rename" ""))

(test "a calendar whose listing failed gets no write"
  (with-sent! '(("Lunch" . 10)))
  (rename! "Lunch" "Late lunch")
  (clear!)
  (mode! "at REPORT /work/" "status 500")
  (sync!)
  (check-equal? 0 (writes))
  (check-equal? '("Late lunch") (titles))
  (mode! "at REPORT /work/" "")
  (sync!)
  (check-equal? '("Late lunch") (server-titles))
  (agree!))

(test "an event made and deleted while its calendar's listing fails does not come back"
  (fresh!)
  (mode! "rename" "1")
  (make! "Lunch" 3 10 12)
  (mode! "at REPORT /work/" "status 500")
  (test-runner:reports-during sync! 0)
  (delete! "Lunch")
  (sync!)
  (mode! "at REPORT /work/" "")
  (sync!)
  (sync!)
  (check-equal? '() (server-titles))
  (check-equal? '() (titles))
  (mode! "rename" ""))

(test "a server that gives no ETag with an event still has it deleted"
  (with-sent! '(("Lunch" . 10)))
  (mode! "noetag" "1")
  (delete! "Lunch")
  (sync!)
  (check-equal? '() (server-titles))
  (check-equal? '() (calendar/store:not-sent))
  (mode! "noetag" ""))

(test "an event that could not be fetched is fetched by the next run"
  (fresh!)
  (calendar-test/account:put! server "work" "a.ics" "From the phone" "0310")
  (mode! "multiget-forgets" "1")
  (mode! "at GET /dav/calendars/robin/work/a.ics" "status 500")
  (test-runner:reports-during sync! 0)
  (check-equal? '() (titles))
  (mode! "multiget-forgets" "")
  (mode! "at GET /dav/calendars/robin/work/a.ics" "")
  (sync!)
  (check-equal? '("From the phone") (titles)))

(test "a yes that kept nothing is not believed, though another field changed meanwhile"
  (with-sent! '(("Lunch" . 10)))
  (rename! "Lunch" "Late lunch")
  (mode! "yes" "1")
  (mode! "hold" "PUT /work/")
  (held-run! (lambda () (change-there! "LOCATION" "LOCATION:Room 9")))
  (mode! "yes" "")
  (check-equal? '("Late lunch") (titles))
  (check-equal? 'refused (state "Late lunch"))
  (check (said? "The server did not keep the change to Late lunch")))

(test "a new event the server took and then deleted, before it was read back, is not sent again"
  (fresh!)
  (make! "Lunch" 3 10 12)
  (mode! "at GET /work/" "status 503")
  (sync!)
  (mode! "at GET /work/" "")
  (calendar-test/sides:server-delete! "Lunch")
  (clear!)
  (sync!)
  (sync!)
  (check-equal? 0 (writes))
  (check-equal? '() (server-titles))
  (check-equal? '() (titles)))

(define (%multistatus . responses)
  (apply string-append "body <?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\">"
    (append responses '("</d:multistatus>"))))

(test "an event listed without an ETag is not read as deleted"
  (with-sent! '(("Lunch" . 10)))
  (advice-add! calendar/sync:%now (lambda (next) (+ (next) 90000)))
  (rename! "Lunch" "Late lunch")
  (mode! "at PROPFIND /work/"
    (%multistatus
      "<d:response><d:href>/dav/calendars/robin/work/</d:href><d:propstat><d:prop><d:sync-token>http://sync.example/99</d:sync-token></d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
      "<d:response><d:href>/dav/calendars/robin/work/Lunch%40calendar.example.ics</d:href><d:propstat><d:prop><d:getetag/></d:prop><d:status>HTTP/1.1 500 Internal Server Error</d:status></d:propstat></d:response>"))
  (sync!)
  (check (not (said? "Late lunch was deleted on the server")))
  (check-equal? '("Late lunch") (server-titles))
  (mode! "at PROPFIND /work/" "")
  (sync!)
  (agree!))
