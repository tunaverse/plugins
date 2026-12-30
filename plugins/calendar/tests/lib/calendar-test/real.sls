#!tuna
(plugin (calendar-test real))
(import (calendar caldav) (calendar event) (calendar merge) (calendar words) (libcurl) (only (base64) bytevector->base64)
        (only (datetime) make-instant make-plain-date make-plain-date-time plain-date-time->zoned-date-time time-zone))

(define calendar-name "Tuna test")

(define second-calendar-name "Tuna test 2")

(define %made-by "@tuna-real-account.example")

(define-condition-type &refused &error %make-refused refused?)

(define (%refuse message . irritants)
  (raise (condition (%make-refused) (make-who-condition 'calendar-test/real:probe!) (make-format-condition)
           (make-message-condition message) (make-irritants-condition irritants))))

(define (%contains? text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (%without text secrets)
  (fold-left (lambda (text secret)
               (let ([n (string-length secret)])
                 (let loop ([i 0] [from 0] [pieces '()])
                   (cond
                     [(> (+ i n) (string-length text))
                      (apply string-append (reverse (cons (substring text from (string-length text)) pieces)))]
                     [(string=? (substring text i (+ i n)) secret)
                      (loop (+ i n) (+ i n) (cons* "***" (substring text from i) pieces))]
                     [else (loop (+ i 1) from pieces)]))))
    text secrets))

(define (%lines path)
  (call-with-input-file path
    (lambda (port)
      (let loop ([found '()])
        (let ([line (get-line port)])
          (if (eof-object? line) (reverse found) (loop (cons line found))))))))

(define (%read-account path)
  "Returns the server's address, the user and the password of the file at PATH."
  (unless (and (file-exists? path) (file-regular? path)) (%refuse "~a is not a file" path))
  (unless (= (get-mode path) #o600) (%refuse "~a has mode ~o, and only mode 600 is read" path (get-mode path)))
  (let ([lines (%lines path)])
    (unless (and (= (length lines) 3) (for-all (lambda (l) (> (string-length l) 0)) lines))
      (%refuse "~a must hold three lines: server, user, password" path))
    (let ([url (calendar/caldav:server-url (car lines))])
      (unless url (%refuse "the server must be an address with no user in it, over HTTPS only"))
      (values url (cadr lines) (caddr lines)))))

(define (%session url user password)
  (let* ([host (calendar/caldav:url-authority url)]
         [basic (bytevector->base64 (string->utf8 (string-append user ":" password)))]
         ;; Google takes no password: its third line is an access token.
         [header (if (%contains? host ".googleusercontent.com")
                     (string-append "Bearer " password)
                     (string-append "Basic " basic))])
    (values
      (calendar/caldav:make-session (if (string=? host "caldav.icloud.com") (list host "*.icloud.com") (list host))
        (lambda (refused?) (and (not refused?) header)))
      (list password basic))))

(define (%named calendars name)
  (filter (lambda (c) (string=? name (calendar/caldav:calendar-name c))) calendars))

(define (%check-calendar named name)
  (unless (= (length named) 1) (%refuse "exactly one calendar must be named ~a" name))
  (unless (calendar/caldav:calendar-writable? (car named)) (%refuse "~a is read-only" name)))

(define (%the-calendars session url say)
  "Returns the home, the calendar Tuna test and the calendar Tuna test 2, or #f for the second when there is none."
  (let-values ([(home addresses calendars) (calendar/caldav:discover session url)])
    (let ([named (%named calendars calendar-name)] [others (%named calendars second-calendar-name)])
      (say "discovery: ~a calendars, ~a named ~a, ~a named ~a, ~a addresses of yours" (length calendars) (length named)
        calendar-name (length others) second-calendar-name (length addresses))
      (%check-calendar named calendar-name)
      (unless (null? others) (%check-calendar others second-calendar-name))
      (values home (car named) (and (pair? others) (car others))))))

(define (%random-name)
  (calendar/event:new-uid))

(define (%event uid title hour . more)
  (string->utf8
    (apply string-append
      "BEGIN:VCALENDAR\nVERSION:2.0\nPRODID:-//Tuna//real account//EN\nBEGIN:VEVENT\nUID:" uid "\nDTSTAMP:20300101T000000Z\n"
      (format "DTSTART:20300315T~2,'0d0000Z\nDTEND:20300315T~2,'0d3000Z\nSUMMARY:~a\n" hour hour title)
      (append more '("END:VEVENT\nEND:VCALENDAR\n")))))

(define (%etag-kind etag)
  (cond
    [(or (not etag) (string=? etag "")) "none"]
    [(and (>= (string-length etag) 2) (string=? "W/" (substring etag 0 2))) "weak"]
    [(char=? #\" (string-ref etag 0)) "strong"]
    [else "unquoted"]))

(define (%kept-as sent got)
  (cond
    [(bytevector=? sent got) "byte for byte"]
    [(calendar/merge:same? sent got) "with the same fields, written otherwise or restamped"]
    [else (format "with other fields: ~a" (calendar/merge:differences sent got))]))

(define (%answer status words)
  (if words (format "~a, ~a" status words) (format "~a" status)))

;; One request's answer or its failure, so one that fails does not end the
;; run before it has cleaned up.
(define (%try say what thunk)
  (guard (c [(calendar/caldav:failure? c)
             (say "~a: ~a" what (calendar/caldav:failure-text c))
             #f])
    (thunk)))

(define (%probe! session home url say made!)
  (define (member name) (calendar/caldav:member-url url name))
  (define (get name)
    (let-values ([(etag data) (calendar/caldav:fetch session url (member name))])
      (values etag data)))
  (define (put name data etag)
    (made! name)
    (let-values ([(status words) (calendar/caldav:put! session url name data etag)])
      (values status words)))
  (define (put-said what name data etag)
    (%try say what (lambda () (let-values ([(status words) (put name data etag)]) (say "~a: ~a" what (%answer status words))))))
  (define (delete-said what name etag)
    (%try say what (lambda () (let-values ([(status words) (calendar/caldav:delete! session url name etag)])
                                (say "~a: ~a" what (%answer status words))))))
  (let* ([uid (string-append (%random-name) %made-by)]
         [name (string-append (%random-name) ".ics")]
         [first (%event uid "trial one" 9 "X-TRIAL;PART=\"a;b\":kept\\,or not\n"
                  "BEGIN:VALARM\nACTION:DISPLAY\nTRIGGER:-PT5M\nDESCRIPTION:soon\nEND:VALARM\n")])
    (%try say "OPTIONS"
      (lambda ()
        (let-values ([(status response bytes) (calendar/caldav:send-request session "OPTIONS" home '() #f)])
          (say "OPTIONS: ~a, DAV: ~a" status (http-response-header response "dav"))
          (say "the server mails guests itself, as the plugin reads that: ~a" (calendar/caldav:mails-guests? session home)))))
    (let ([start (%try say "PROPFIND, the sync token" (lambda () (calendar/caldav:collection-token session url)))])
      (say "PROPFIND, the sync token: ~a" (cond [(not start) "none"] [(string=? "" start) "none"] [else "given"]))
      (%try say "PUT, a new event" (lambda ()
                                     (let-values ([(status words) (put name first #f)])
                                       (say "PUT If-None-Match, a new event: ~a" (%answer status words)))))
      (let-values ([(etag data) (get name)])
        (cond
          [(not data)
           (say "GET: the event is not at its name; a listing names ~a"
             (let-values ([(members folder) (calendar/caldav:list-members session url)]) (map car members)))]
          [else
           (say "GET: ETag ~a, kept ~a" (%etag-kind etag) (%kept-as first data))
           (put-said "PUT If-None-Match over it (412 expected)" name first #f)
           (let-values ([(etag data) (get name)])
             (put-said "PUT If-Match, a change" name (%event uid "trial one, changed" 10) etag)
             (put-said "PUT with a stale If-Match (412 expected)" name (%event uid "trial one, stale" 11) etag)
             (delete-said "DELETE with a stale If-Match (412 expected)" name etag))
           (let-values ([(etag data) (get name)])
             (say "after those, the event is ~a" (if data "there" "gone: DELETE ignores If-Match")))
           (put-said "PUT the same UID under another name (409 expected)" (string-append (%random-name) ".ics") first #f)]))
      (%try say "PROPFIND, a listing"
        (lambda ()
          (let-values ([(members folder) (calendar/caldav:list-members session url)])
            (say "PROPFIND, a listing: ~a members" (length members))
            (let ([got (calendar/caldav:multiget session url (map cadr members))])
              (say "REPORT multiget: ~a of ~a bodies" (length got) (length members))))))
      (%try say "REPORT calendar-query"
        (lambda () (say "REPORT calendar-query: ~a events" (calendar/caldav:count-events session url))))
      (let-values ([(etag data) (get name)])
        (when data (delete-said "DELETE If-Match, the current version" name etag)))
      (let-values ([(etag data) (get name)])
        (say "GET after it: ~a" (if data "the event is still there" "gone")))
      (delete-said "DELETE of what is not there (404 expected)" name "\"none\"")
      (when (and start (not (string=? "" start)))
        (%try say "REPORT sync-collection"
          (lambda ()
            (let-values ([(changes token truncated? folder) (calendar/caldav:sync-changes session url start)])
              (say "REPORT sync-collection since the start: ~a, the deleted event ~a"
                (if changes (format "~a changes" (length changes)) "the token refused")
                (if (and changes (exists cadddr changes)) "listed as gone" "not listed")))))
        (%try say "REPORT sync-collection with a token never given"
          (lambda ()
            (let-values ([(changes token truncated? folder)
                          (calendar/caldav:sync-changes session url "http://example.invalid/never-given")])
              (say "REPORT sync-collection with a token never given: ~a" (if changes "answered as if valid" "refused")))))))
    (%try say "PROPFIND of a calendar that is not there"
      (lambda ()
        (say "PROPFIND of a calendar that is not there, read as: ~a"
          (or (calendar/caldav:calendar-gone session (string-append home (%random-name) "/")) "no word of it"))))))

(define %stamp (make-instant 1900000000 0))

(define (%series uid)
  "Returns the data of a weekly event of four, as the plugin writes one."
  (let* ([zone (time-zone "Europe/London")]
         [at (lambda (hour) (plain-date-time->zoned-date-time (make-plain-date-time 2030 3 15 hour 0) zone))]
         [data (calendar/event:text (calendar/event:new uid %stamp "trial series" "" (at 9) (at 10)))])
    (calendar/event:text
      (calendar/event:edit (calendar/event:parse data) "" 'all
        (calendar/event:make-change #f #f #f #f #f #f (calendar/words:make-repeat 'weekly 1 '() '() #f 4)) %stamp '()))))

(define (%with-one-changed data)
  "Returns DATA with its second instance renamed and its third left out."
  (let* ([calendars (calendar/event:parse data)]
         [changed (calendar/event:edit calendars "2030-03-22T09:00:00" 'one
                    (calendar/event:make-change "trial series, this one" #f #f #f #f #f #f) %stamp '())]
         [changed (calendar/event:parse (calendar/event:text changed))])
    (calendar/event:text (calendar/event:delete-instance changed "2030-03-29T09:00:00" %stamp '()))))

(define (%instances data)
  (let-values ([(found expanded?)
                (calendar/event:occurrences (calendar/event:parse data) (make-plain-date 2030 1 1) (make-plain-date 2031 1 1)
                  (time-zone "Europe/London"))])
    (length found)))

(define (%probe-series! session url say made!)
  (let* ([uid (string-append (%random-name) %made-by)]
         [name (string-append (%random-name) ".ics")]
         [whole (%series uid)]
         [altered (%with-one-changed whole)])
    (define (get) (calendar/caldav:fetch session url (calendar/caldav:member-url url name)))
    (%try say "PUT, a series"
      (lambda ()
        (made! name)
        (let-values ([(status words) (calendar/caldav:put! session url name whole #f)])
          (say "PUT, a series: ~a" (%answer status words)))))
    (let-values ([(etag data) (get)])
      (cond
        [(not data) (say "GET: the series is not at its name")]
        [else
         (say "GET the series: kept ~a, ~a instances" (%kept-as whole data) (%instances data))
         (%try say "PUT, one instance changed and one deleted"
           (lambda ()
             (let-values ([(status words) (calendar/caldav:put! session url name altered etag)])
               (say "PUT, one instance changed and one deleted: ~a" (%answer status words)))))
         (let-values ([(etag data) (get)])
           (if data
               (begin
                 (say "GET it: kept ~a, ~a instances (3 expected)" (%kept-as altered data) (%instances data))
                 (%try say "DELETE the series"
                   (lambda ()
                     (let-values ([(status words) (calendar/caldav:delete! session url name etag)])
                       (say "DELETE the series: ~a" (%answer status words))))))
               (say "GET it: the series is not there")))]))))

;; What a move does: the event made in the other calendar while it is still in
;; the first, then deleted from there.
(define (%probe-move! session from to say made! made-second!)
  (let* ([uid (string-append (%random-name) %made-by)]
         [name (string-append (%random-name) ".ics")]
         [data (%event uid "trial move" 9)])
    (define (get url) (calendar/caldav:fetch session url (calendar/caldav:member-url url name)))
    (define (put what url made)
      (%try say what
        (lambda ()
          (made name)
          (let-values ([(status words) (calendar/caldav:put! session url name data #f)])
            (say "~a: ~a" what (%answer status words))))))
    (put (format "PUT, an event in ~a" calendar-name) from made!)
    (put (format "PUT the same event in ~a, while it is in ~a" second-calendar-name calendar-name) to made-second!)
    (let-values ([(etag data) (get to)])
      (say "GET in ~a: ~a" second-calendar-name (if data "there" "not there")))
    (let-values ([(etag data) (get from)])
      (when data
        (%try say (format "DELETE from ~a" calendar-name)
          (lambda ()
            (let-values ([(status words) (calendar/caldav:delete! session from name etag)])
              (say "DELETE from ~a: ~a" calendar-name (%answer status words)))))))
    (let-values ([(etag data) (get to)])
      (cond
        [data
         (say "the move leaves it in ~a" second-calendar-name)
         (calendar/caldav:delete! session to name etag)]
        [else (say "after it, ~a does not have it" second-calendar-name)]))))

;; A server may keep an event under a name of its own, where its UID still
;; says a run made it.
(define (%clean-up! session url name say made)
  (let-values ([(members folder) (calendar/caldav:list-members session url)])
    (let loop ([rest members] [kept 0])
      (if (null? rest)
          (say "left in ~a: ~a events" name kept)
          (let ([member-name (car (car rest))])
            (let-values ([(etag data) (calendar/caldav:fetch session url (cadr (car rest)))])
              (cond
                [(not data) (loop (cdr rest) kept)]
                [(or (member member-name made)
                     (let ([uid (calendar/event:uid (calendar/event:parse data))])
                       (and uid (%contains? uid %made-by))))
                 (calendar/caldav:delete! session url member-name etag)
                 (loop (cdr rest) kept)]
                [else (loop (cdr rest) (+ kept 1))])))))))

(define (%empty! session url name)
  (let-values ([(members folder) (calendar/caldav:list-members session url)])
    (unless (null? members) (%refuse "~a is not empty" name))))

(define (probe! path write)
  "Tries each request on the server of the account file at PATH, in its empty calendar Tuna test and, for a move, its empty calendar Tuna test 2 if it has one, calling WRITE with each line of what it does, none holding the password. Refuses, writing nothing to the server, a file or a calendar it may not use."
  (let-values ([(url user password) (%read-account path)])
    (let-values ([(session secrets) (%session url user password)])
      (define (say format-string . arguments)
        (write (%without (apply format format-string arguments) secrets)))
      (dynamic-wind
        void
        (lambda ()
          (let-values ([(home calendar other) (%the-calendars session url say)])
            (let ([at (calendar/caldav:calendar-url calendar)] [second (and other (calendar/caldav:calendar-url other))]
                  [made '()] [made-second '()])
              (define (made! name) (set! made (cons name made)))
              (define (made-second! name) (set! made-second (cons name made-second)))
              (%empty! session at calendar-name)
              (when second (%empty! session second second-calendar-name))
              (say "~a: colour ~a, sync-collection ~a" calendar-name (calendar/caldav:calendar-color calendar)
                (if (calendar/caldav:calendar-sync? calendar) "offered" "not offered"))
              (calendar/caldav:allow-writes! session (if second (list at second) (list at)))
              (dynamic-wind
                void
                (lambda ()
                  (%probe! session home at say made!)
                  (%probe-series! session at say made!)
                  (if second
                      (%probe-move! session at second say made! made-second!)
                      (say "move to another calendar: left out, since there is no calendar named ~a" second-calendar-name)))
                (lambda ()
                  (%clean-up! session at calendar-name say made)
                  (when second (%clean-up! session second second-calendar-name say made-second)))))))
        (lambda () (calendar/caldav:session-close! session))))))
