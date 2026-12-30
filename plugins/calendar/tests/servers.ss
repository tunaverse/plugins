#!tuna
(import (tuna) (test) (test-runner) (test-user) (calendar) (calendar store) (calendar accounts) (calendar sync) (calendar caldav)
        (calendar event) (calendar words) (calendar-test account) (calendar-test feed) (calendar-test sides) (calendar-test events)
        (processes) (libcurl) (sqlite) (only (base64) bytevector->base64) (only (datetime) current-instant make-plain-date))

(putenv "TZ" "Europe/London")

(unless (and (processes:program-path "radicale") (processes:program-path "xandikos"))
  (test-runner:skip-file "radicale and xandikos are not installed"))

(define user "robin")
(define password calendar-test/account:password)
(define folder (let-values ([(status output errors) (processes:run "mktemp" '("-d") #f (processes:options [separate-stderr #t]))])
                 (let ([text (utf8->string output)]) (substring text 0 (- (string-length text) 1)))))

(define (contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (start! program ready arguments)
  "Starts a server on a free port, which ARGUMENTS takes, and returns the port and process once it says READY."
  (let try ([tries 0])
    (when (= tries 10) (error 'servers-test "no port found"))
    (let* ([port (+ 20000 (random 20000))] [said ""]
           [process (processes:start program (arguments port)
                      (lambda (bytes end) (unless (eof-object? bytes) (set! said (string-append said (utf8->string (bytevector-copy bytes))))))
                      (lambda (status) (void))
                      (processes:options [query-on-exit #f]))])
      (test-runner:wait-until (lambda () (or (processes:status process) (contains? said ready))))
      (if (processes:status process)
          (try (+ tries 1))
          (values port process)))))

(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

;; What another program does is done apart from the plugin.
(define client (make-http-client))

(define (request! method url headers body)
  (let ([response (http-request client method url
                    (cons (cons "Authorization" (string-append "Basic " (bytevector->base64 (string->utf8 (string-append user ":" password)))))
                      headers)
                    (and body (string->utf8 body)))])
    (unless (< (http-response-status response) 300)
      (error 'servers-test "the server refused" method url (http-response-status response)))))

(define (make-calendar! url name)
  (request! "MKCALENDAR" url '(("Content-Type" . "application/xml"))
    (format "<?xml version=\"1.0\"?><c:mkcalendar xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\"><d:set><d:prop><d:displayname>~a</d:displayname></d:prop></d:set></c:mkcalendar>" name)))

(define (put! url uid title day)
  (request! "PUT" (string-append url uid ".ics") '(("Content-Type" . "text/calendar"))
    (calendar-test/feed:event uid title (string-append "2027" day "T120000Z") (string-append "2027" day "T130000Z"))))

(define (delete! url uid) (request! "DELETE" (string-append url uid ".ics") '() #f))

(define (get url)
  "Returns the data the server holds at URL, with LF line ends, or #f."
  (let ([response (http-request client "GET" url
                    (list (cons "Authorization" (string-append "Basic " (bytevector->base64 (string->utf8 (string-append user ":" password)))))))])
    (and (= 200 (http-response-status response))
         (list->string (remv #\return (string->list (utf8->string (http-response-body response))))))))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db))
  (calendar/store:refresh!))

(define titles calendar-test/account:titles)
(define sync! calendar-test/account:sync!)

(define (data-of title)
  (utf8->string (calendar/store:data (calendar-test/sides:id title))))

(define (calendar-of kind)
  (calendar/store:calendar-id (find (lambda (c) (string=? kind (calendar/store:calendar-name c))) (calendar/store:calendars))))

(define (uid-of title) (calendar/event:uid (calendar/event:parse (calendar/store:data (calendar-test/sides:id title)))))

;; Every step leaves this computer and the server with the same text.
(define (check-same! calendar-url title uid)
  (check-equal? (get (string-append calendar-url uid ".ics")) (data-of title))
  (check-equal? 0 (calendar/store:waiting))
  (check-equal? '() (calendar/store:not-sent)))

(define (check-push! kind calendar-url)
  (calendar/store:add! (calendar-of kind)
    (calendar-test/events:data "Made" (calendar-test/events:at 3 14 9 0) (calendar-test/events:at 3 14 10 0)))
  (sync!)
  (sync!)
  (let ([uid (uid-of "Made")])
    (check-same! calendar-url "Made" uid)
    (calendar-test/sides:rename! "Made" "Changed")
    (sync!)
    (check-same! calendar-url "Changed" uid)
    (check (contains? (get (string-append calendar-url uid ".ics")) "SUMMARY:Changed"))
    (let ([there (get (string-append calendar-url uid ".ics"))])
      (request! "PUT" (string-append calendar-url uid ".ics") '(("Content-Type" . "text/calendar"))
        (calendar-test/sides:with-line there "LOCATION" "LOCATION:Set there")))
    (calendar-test/sides:rename! "Changed" "Changed here")
    (sync!)
    (check (contains? (get (string-append calendar-url uid ".ics")) "SUMMARY:Changed here"))
    (check (contains? (get (string-append calendar-url uid ".ics")) "LOCATION:Set there"))
    (check-same! calendar-url "Changed here" uid)
    (let ([there (get (string-append calendar-url uid ".ics"))])
      (request! "PUT" (string-append calendar-url uid ".ics") '(("Content-Type" . "text/calendar"))
        (calendar-test/sides:with-line there "SUMMARY" "SUMMARY:Theirs")))
    (calendar-test/sides:rename! "Changed here" "Mine")
    (sync!)
    (check-equal? 'conflict (calendar-test/sides:state "Mine"))
    (check (contains? (get (string-append calendar-url uid ".ics")) "SUMMARY:Theirs"))
    (calendar/store:keep-mine! (calendar-test/sides:id "Mine"))
    (sync!)
    (check-same! calendar-url "Mine" uid)
    (calendar-test/sides:delete! "Mine")
    (sync!)
    (check-equal? #f (get (string-append calendar-url uid ".ics")))
    (check-equal? 0 (calendar/store:waiting))
    (calendar/store:undo!)
    (sync!)
    (sync!)
    (check-same! calendar-url "Mine" uid)
    (calendar-test/sides:delete! "Mine")
    (sync!)
    (check-equal? #f (get (string-append calendar-url uid ".ics")))))

(define (calendar-named kind)
  (find (lambda (c) (string=? kind (calendar/store:calendar-name c))) (calendar/store:calendars)))

;; A calendar deleted on the server keeps what was not sent.
(define (check-deleted! kind calendar-url)
  (calendar/store:add! (calendar-of kind)
    (calendar-test/events:data "Kept" (calendar-test/events:at 3 15 9 0) (calendar-test/events:at 3 15 10 0)))
  (sync!)
  (calendar-test/sides:rename! "Kept" "Still kept")
  (request! "DELETE" calendar-url '() #f)
  (sync!)
  (sync!)
  (check (calendar/store:calendar-gone? (calendar-named kind)))
  (check-equal? '("Still kept") (titles))
  (check-equal? 'conflict (calendar-test/sides:state "Still kept"))
  (calendar/store:let-go! (calendar-test/sides:id "Still kept"))
  (check-equal? #f (calendar-named kind)))

(define (occurrences-of title)
  (filter (lambda (o) (string=? title (calendar/store:occurrence-title o)))
    (calendar/store:events (make-plain-date 2027 1 1) (make-plain-date 2028 1 1))))

;; A series with one instance changed and one deleted, then split at its
;; third: the server holds both halves as here.
(define (check-series! kind calendar-url)
  (let* ([data (calendar-test/events:data "Series" (calendar-test/events:at 4 5 9 0) (calendar-test/events:at 4 5 10 0))]
         [series (calendar/event:text
                   (calendar/event:edit (calendar/event:parse data) "" 'all
                     (calendar/event:make-change #f #f #f #f #f #f (calendar/words:make-repeat 'weekly 1 '() '() #f 6))
                     stamp '()))])
    (calendar/store:add! (calendar-of kind) series)
    (sync!)
    (let* ([uid (uid-of "Series")]
           [instance (lambda (n) (cdr (calendar/store:occurrence-ref (list-ref (occurrences-of "Series") n))))]
           [change (lambda (cals)
                     (calendar/store:change! (calendar-test/sides:id "Series") (calendar/store:data (calendar-test/sides:id "Series"))
                       (calendar/event:text cals)))]
           [parsed (lambda () (calendar/event:parse (calendar/store:data (calendar-test/sides:id "Series"))))])
      (change (calendar/event:edit (parsed) (instance 1) 'one
                (calendar/event:make-change #f "Elsewhere" #f #f #f #f #f) stamp '()))
      (change (calendar/event:delete-instance (parsed) (instance 3) stamp '()))
      (sync!)
      (check-same! calendar-url "Series" uid)
      (check-equal? 5 (length (occurrences-of "Series")))
      (let-values ([(before after) (calendar/event:split (parsed) (instance 2) (calendar/event:new-uid) stamp '())])
        (let ([later (calendar/event:edit after (instance 2) 'all
                       (calendar/event:make-change "Later" #f #f #f #f #f #f) stamp '())])
          (calendar/store:split! (calendar-test/sides:id "Series") (calendar/store:data (calendar-test/sides:id "Series"))
            (calendar/event:text before) (calendar/event:text later))))
      (sync!)
      (sync!)
      (check-equal? 0 (calendar/store:waiting))
      (check-equal? '() (calendar/store:not-sent))
      (check-equal? '(2 3) (list (length (occurrences-of "Series")) (length (occurrences-of "Later"))))
      (check-same! calendar-url "Series" uid)
      (check-same! calendar-url "Later" (uid-of "Later"))
      (calendar-test/sides:delete! "Series")
      (calendar-test/sides:delete! "Later")
      (sync!)
      (check-equal? #f (get (string-append calendar-url uid ".ics"))))))

;; A move is a new event in the other calendar, then a delete in the first,
;; which some servers may refuse for the UID they share meanwhile.
(define (check-move! kind calendar-url other-url)
  (calendar/store:add! (calendar-of kind)
    (calendar-test/events:data "Moving" (calendar-test/events:at 4 6 9 0) (calendar-test/events:at 4 6 10 0)))
  (sync!)
  (let ([uid (uid-of "Moving")])
    (calendar/store:move! (calendar-test/sides:id "Moving") (calendar/store:data (calendar-test/sides:id "Moving"))
      (calendar-of "Other") (calendar/store:data (calendar-test/sides:id "Moving")))
    (sync!)
    (sync!)
    (check-equal? '() (calendar/store:not-sent))
    (check-equal? #f (get (string-append calendar-url uid ".ics")))
    (check-same! other-url "Moving" uid)
    (calendar-test/sides:delete! "Moving")
    (sync!)))

(define stamp (current-instant))

(define (check-pull! kind url calendar-url other-url)
  (make-calendar! calendar-url kind)
  (make-calendar! other-url "Other")
  (put! calendar-url "a" "Lunch" "0310")
  (put! calendar-url "b" "Review" "0311")
  (let ([host (let ([from (+ 3 (let loop ([i 0]) (if (char=? (string-ref url i) #\:) i (loop (+ i 1)))))])
                (let loop ([i from]) (if (char=? (string-ref url i) #\/) (substring url from i) (loop (+ i 1)))))])
    (let ([session (calendar/accounts:session (list host) user password)])
      (let-values ([(home addresses calendars) (calendar/caldav:discover session url)])
        (calendar/store:set-two-way!
          (calendar/accounts:add! kind url user home (list host) addresses (calendar/caldav:mails-guests? session home)
            (map calendar/sync:listed-calendar calendars) '() password)
          #t)
        (calendar/caldav:session-close! session))))
  (sync!)
  (let ([account (car (calendar/store:synced-accounts))])
    (check-equal? #f (calendar/sync:state (calendar/store:account-id account)))
    (check (find (lambda (c) (string=? kind (calendar/store:calendar-name c))) (calendar/store:calendars)))
    (check-equal? '("Lunch" "Review") (titles))
    (put! calendar-url "a" "Lunch with Ana" "0310")
    (put! calendar-url "c" "Walk" "0312")
    (delete! calendar-url "b")
    (sync!)
    (check-equal? '("Lunch with Ana" "Walk") (titles))
    (sql! "update calendar set token = 'http://no.example/token' where url <> ''")
    (put! calendar-url "d" "Retro" "0313")
    (sync!)
    (check-equal? '("Lunch with Ana" "Walk" "Retro") (titles))
    (sql! "update calendar set listed = listed + 10000000 where url <> ''")
    (delete! calendar-url "d")
    (sync!)
    (check-equal? '("Lunch with Ana" "Walk") (titles))
    (check-push! kind calendar-url)
    (check-series! kind calendar-url)
    (check-move! kind calendar-url other-url)
    (check-deleted! kind calendar-url)
    (calendar/accounts:remove! account)
    (check-equal? '() (titles))))

(calendar/store:open!)

(test "Radicale: its calendars are discovered and pulled, and what is made, changed and deleted here is sent"
  (call-with-output-file (string-append folder "/htpasswd")
    (lambda (port) (put-string port (string-append user ":" password "\n"))))
  (let-values ([(port process)
                (start! "radicale" "ready"
                  (lambda (port)
                    (list (format "--server-hosts=127.0.0.1:~a" port) "--auth-type=htpasswd"
                      (string-append "--auth-htpasswd-filename=" folder "/htpasswd") "--auth-htpasswd-encryption=plain"
                      "--auth-delay=0" (string-append "--storage-filesystem-folder=" folder "/radicale")
                      "--logging-level=info" "--config=")))])
    (let ([url (format "http://127.0.0.1:~a/" port)])
      (check-pull! "Radicale" url (format "~arobin/tuna/" url) (format "~arobin/other/" url)))
    (processes:stop! process)))

(test "Xandikos: its calendars are discovered and pulled, and what is made, changed and deleted here is sent"
  (let-values ([(port process)
                ;; It prints "Listening on" before it listens.
                (start! "xandikos" "Web interface available"
                  (lambda (port)
                    (list "serve" "-d" (string-append folder "/xandikos") "-l" "127.0.0.1" "-p" (number->string port)
                      "--defaults" "--current-user-principal" "/robin/" "--state-dir" (string-append folder "/state")
                      "--no-detect-systemd")))])
    (let ([url (format "http://127.0.0.1:~a/" port)])
      (check-pull! "Xandikos" url (format "~arobin/calendars/tuna/" url) (format "~arobin/calendars/other/" url)))
    (processes:stop! process)))

(processes:run "rm" (list "-rf" folder) #f (processes:options [separate-stderr #t]))
