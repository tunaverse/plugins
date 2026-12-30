#!tuna
(import (tuna) (test) (calendar event) (calendar words) (ical)
        (only (datetime) time-zone make-plain-date make-plain-date-time plain-date? plain-date-time? instant? current-instant
              make-instant instant-seconds instant->iso8601 plain-date->iso8601 plain-date-add plain-date-time->iso8601 plain-date-time->zoned-date-time
              zoned-date-time? zoned-date-time-instant zoned-date-time->plain-date-time zoned-date-time->plain-date instant->zoned-date-time
              plain-date-time-year plain-date-time-month plain-date-time-day plain-date-time-hour plain-date-time-minute
              plain-date-time-second plain-date-year plain-date-month plain-date-day span iso8601->plain-date-time))

(define addresses '("robin@home.example"))

;; A zone only the file defines, whose clocks change.
(define odd-zone
  '("BEGIN:VTIMEZONE" "TZID:Odd/Zone" "BEGIN:DAYLIGHT" "DTSTART:19700329T020000" "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU"
    "TZOFFSETFROM:+0200" "TZOFFSETTO:+0300" "END:DAYLIGHT" "BEGIN:STANDARD" "DTSTART:19701025T030000"
    "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU" "TZOFFSETFROM:+0300" "TZOFFSETTO:+0200" "END:STANDARD" "END:VTIMEZONE"))

(define (pick . items) (list-ref items (random (length items))))
(define (chance n) (< (random 100) n))

(define (pad n width)
  (let loop ([s (number->string n)])
    (if (< (string-length s) width) (loop (string-append "0" s)) s)))

;; A series is its lines, its kind and zone.
(define (stamp-time wall) wall)

(define (day-of year month day) (make-plain-date year month day))

(define (ymd date) (let ([t (plain-date->iso8601 date)]) (string-append (substring t 0 4) (substring t 5 7) (substring t 8 10))))

(define (hms h m) (string-append (pad h 2) (pad m 2) "00"))

(define (random-series)
  (let* ([kind (pick 'zoned 'zoned 'zoned 'utc 'floating 'date 'odd)]
         [zone (case kind [(zoned) (pick "Europe/London" "America/New_York" "Australia/Lord_Howe" "Asia/Kolkata")] [(odd) "Odd/Zone"] [else #f])]
         [first (plain-date-add (make-plain-date 2027 1 1) (span [days (random 330)]))]
         [hour (pick 0 1 2 9 9 14 23)] [minute (pick 0 30 45)]
         [time (lambda (date h m)
                 (case kind
                   [(date) (ymd date)]
                   [(utc) (string-append (ymd date) "T" (hms h m) "Z")]
                   [else (string-append (ymd date) "T" (hms h m))]))]
         [prop (lambda (name value)
                 (case kind
                   [(date) (format "~a;VALUE=DATE:~a" name value)]
                   [(zoned odd) (format "~a;TZID=~a:~a" name zone value)]
                   [else (format "~a:~a" name value)]))]
         [end-time (if (eq? kind 'date)
                       (time (plain-date-add first (span [days (pick 1 1 3)])) 0 0)
                       (let ([h (min 23 (+ hour (pick 0 1)))]) (time first h (if (= h hour) (+ minute 14) minute))))]
         [rule (string-append
                 (pick "FREQ=DAILY" "FREQ=DAILY;INTERVAL=3" "FREQ=WEEKLY" "FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE,FR;WKST=SU"
                   "FREQ=WEEKLY;BYDAY=TU,TH" "FREQ=MONTHLY" "FREQ=MONTHLY;BYDAY=2TU" "FREQ=MONTHLY;BYDAY=-1FR"
                   "FREQ=MONTHLY;BYMONTHDAY=12" "FREQ=MONTHLY;BYMONTHDAY=3,27" "FREQ=MONTHLY;BYMONTHDAY=-2"
                   "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1" "FREQ=YEARLY" "FREQ=YEARLY;BYMONTH=3;BYMONTHDAY=9"
                   "FREQ=HOURLY;INTERVAL=7" "FREQ=DAILY;BYHOUR=2,3" "FREQ=DAILY;BYDAY=MO,TU,WE,TH,FR")
                 (pick ";COUNT=8" ";COUNT=12" (format ";UNTIL=~a" (if (eq? kind 'date) (ymd (plain-date-add first (span [days 100])))
                                                                        (if (eq? kind 'floating) (time (plain-date-add first (span [days 100])) 23 59)
                                                                            (string-append (ymd (plain-date-add first (span [days 100]))) "T235959Z")))) ""))]
         [rule (if (and (eq? kind 'date) (memv 0 (list (if (or (string-contains rule "HOURLY") (string-contains rule "BYHOUR")) 0 1))))
                   "FREQ=DAILY;COUNT=6" rule)]
         [master (list (prop "DTSTART" (time first hour minute)) (prop "DTEND" end-time) (string-append "RRULE:" rule))])
    (let* ([base (make-calendar zone kind (cons* "BEGIN:VEVENT" "UID:s@x.example" "SUMMARY:base" "LOCATION:here" (append master (list "END:VEVENT"))) '())]
           [instances (ical-occurrences (list base) (make-plain-date 2027 1 1) (make-plain-date 2029 1 1) (time-zone "UTC"))]
           [some (lambda () (and (pair? instances) (list-ref instances (random (length instances)))))]
           [rid-text (lambda (o) (rid-line prop (ical-occurrence-recurrence-id o)))]
           [exdates (if (chance 30) (let ([o (some)]) (if o (list (string-append (rid-text o) "")) '())) '())]
           [exdates (map (lambda (l) (replace-name l "EXDATE")) exdates)]
           [rdates (if (chance 20) (list (prop "RDATE" (time (plain-date-add first (span [days (+ 2 (random 50))])) (pick 8 16) 0))) '())]
           [override (lambda (o ranged)
                       (let* ([rid (ical-occurrence-recurrence-id o)]
                              [value (value-text rid)]
                              [moved (+ 0 (random 4))])
                         (list "BEGIN:VEVENT" "UID:s@x.example" (string-append "SUMMARY:" (pick "base" "own"))
                           (if ranged
                               (insert-param (replace-name (rid-line prop rid) "RECURRENCE-ID") "RANGE=THISANDFUTURE")
                               (replace-name (rid-line prop rid) "RECURRENCE-ID"))
                           (prop "DTSTART" (later-text rid kind moved))
                           (prop "DTEND" (later-text rid kind (+ moved 1)))
                           "END:VEVENT")))]
           [picked (let loop ([chances '(35 20 10)] [ranged '(#f #f #t)] [seen '()] [out '()])
                     (if (null? chances)
                         (reverse out)
                         (let ([o (and (chance (car chances)) (some))])
                           (if (and o (not (member (ical-occurrence-recurrence-id o) seen)))
                               (loop (cdr chances) (cdr ranged) (cons (ical-occurrence-recurrence-id o) seen)
                                 (cons (override o (car ranged)) out))
                               (loop (cdr chances) (cdr ranged) seen out)))))]
           [overrides (apply append picked)])
      (make-calendar zone kind
        (cons* "BEGIN:VEVENT" "UID:s@x.example" "SUMMARY:base" "LOCATION:here" (append master exdates rdates (list "END:VEVENT")))
        overrides))))

(define (string-contains text part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length text))
         (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (value-text value)
  (cond
    [(plain-date? value) (ymd value)]
    [(instant? value) (let ([t (instant->iso8601 value)])
                        (string-append (substring t 0 4) (substring t 5 7) (substring t 8 10) "T" (substring t 11 13) (substring t 14 16) (substring t 17 19) "Z"))]
    [else (let ([t (plain-date-time->iso8601 value)])
            (string-append (substring t 0 4) (substring t 5 7) (substring t 8 10) "T" (substring t 11 13) (substring t 14 16) (substring t 17 19)))]))

(define (rid-line prop value) (prop "EXDATE" (value-text value)))

(define (replace-name line name)
  (let loop ([i 0])
    (if (memv (string-ref line i) '(#\; #\:))
        (string-append name (substring line i (string-length line)))
        (loop (+ i 1)))))

(define (insert-param line param)
  (let loop ([i 0])
    (if (memv (string-ref line i) '(#\; #\:))
        (string-append (substring line 0 i) ";" param (substring line i (string-length line)))
        (loop (+ i 1)))))

(define (later-text rid kind hours)
  (cond
    [(plain-date? rid) (ymd (plain-date-add rid (span [days hours])))]
    [(instant? rid) (value-text (make-instant (+ (instant-seconds rid) (* 3600 hours)) 0))]
    [else (let* ([z (plain-date-time->zoned-date-time rid (time-zone "UTC"))]
                 [later (instant->zoned-date-time (make-instant (+ (instant-seconds (zoned-date-time-instant z)) (* 3600 hours)) 0) (time-zone "UTC"))])
            (value-text (zoned-date-time->plain-date-time later)))]))

(define (make-calendar zone kind master overrides)
  (let-values ([(out take) (open-string-output-port)])
    (for-each (lambda (line) (put-string out line) (put-string out "\r\n"))
      (append (list "BEGIN:VCALENDAR" "VERSION:2.0" "PRODID:-//test//EN")
        (if (eq? kind 'odd) odd-zone '())
        master overrides (list "END:VCALENDAR")))
    (car (ical-read (string->utf8 (take))))))

;;; What chez-ical lists

(define utc (time-zone "UTC"))

(define (seconds t)
  (cond
    [(plain-date? t) (plain-date->iso8601 t)]
    [(zoned-date-time? t) (instant-seconds (zoned-date-time-instant t))]
    [(instant? t) (instant-seconds t)]
    [else (instant-seconds (zoned-date-time-instant (plain-date-time->zoned-date-time t utc)))]))

(define (rid o) (let ([r (ical-occurrence-recurrence-id o)]) (if r (value-text r) "")))

(define (listed calendar)
  (map (lambda (o)
         (list (rid o) (seconds (ical-occurrence-start o)) (seconds (ical-occurrence-end o))
           (ical-value (ical-occurrence-component o) "SUMMARY" "")))
    (ical-occurrences (list calendar) (make-plain-date 2026 1 1) (make-plain-date 2031 1 1) utc)))

(define (sorted list-of) (list-sort (lambda (a b) (string<? (format "~s" a) (format "~s" b))) list-of))

;; What a Tuna would show after writing the data and reading it back.
(define (again calendars) (car (calendar/event:parse (calendar/event:text calendars))))

(define (instances calendar)
  (ical-occurrences (list calendar) (make-plain-date 2027 1 1) (make-plain-date 2029 1 1) utc))

(define (changed-alone? o)
  (let ([property (ical-find-property (ical-occurrence-component o) "RECURRENCE-ID")])
    (and property (not (ical-property-param property "RANGE"))
         (string=? (value-text (ical-property-value property)) (value-text (ical-occurrence-recurrence-id o))))))

(define (rid-of o)
  (let ([r (ical-occurrence-recurrence-id o)])
    (cond
      [(plain-date? r) (plain-date->iso8601 r)]
      [(plain-date-time? r) (plain-date-time->iso8601 r)]
      [else (instant->iso8601 r)])))

(define stamp (make-instant 1900000000 0))

(define (change . fields)
  (let ([get (lambda (name) (cond [(assq name fields) => cdr] [else #f]))])
    (calendar/event:make-change (get 'title) (get 'place) (get 'notes) (get 'start) (get 'end) (get 'zone) (get 'rule))))

;; The start and end of an instance moved by STEP seconds, as the zone shown
;; says it: the form gives a zoned time, or a date.
(define (moved-times o step)
  (let ([start (ical-occurrence-start o)] [end (ical-occurrence-end o)])
    (cond
      [(plain-date? start)
       (values (plain-date-add start (span [days (div step 86400)])) (plain-date-add end (span [days (div step 86400)])))]
      [else
       (let ([at (lambda (t) (instant->zoned-date-time (make-instant (+ (seconds t) step) 0) utc))])
         (values (at start) (at end)))])))

(define failures '())
(define (fail! label seed expected found)
  (when (< (length failures) 5)
    (set! failures (cons (list label seed expected found) failures))))

(define (without rows other) (filter (lambda (r) (not (member r other))) rows))

;; A series without end is listed to 2031, so what a move takes past 2030
;; is left out of both.
(define (near rows)
  (filter (lambda (r) (let ([s (cadr r)]) (if (string? s) (string<? s "2030") (< s 1893456000)))) rows))

;; The lines of DATA but those a change of a place writes.
(define (kept-lines data)
  (let loop ([chars (string->list (utf8->string data))] [line '()] [out '()])
    (cond
      [(null? chars)
       (filter (lambda (l)
                 (not (exists (lambda (name) (and (>= (string-length l) (string-length name)) (string=? name (substring l 0 (string-length name)))))
                        '("LOCATION" "DTSTAMP" "LAST-MODIFIED"))))
         (reverse out))]
      [(char=? (car chars) #\newline) (loop (cdr chars) '() (cons (list->string (reverse line)) out))]
      [else (loop (cdr chars) (cons (car chars) line) out)])))

(define (two-on-a-day? rows)
  (let ([days (map (lambda (r) (substring (car r) 0 8)) rows)])
    (not (= (length days) (let loop ([d days] [seen '()]) (cond [(null? d) (length seen)] [(member (car d) seen) (loop (cdr d) seen)] [else (loop (cdr d) (cons (car d) seen))]))))))

(define (clocked? calendar)
  (let ([rule (ical-value (car (ical-find-components calendar "VEVENT")) "RRULE")])
    (or (eq? (ical-recur-frequency rule) 'hourly) (pair? (ical-recur-by-hour rule)))))

(define (counted rows)
  ;; By the slot, which the zone and the hour do not move to another year.
  (length (filter (lambda (r) (string<? (car r) "2028")) rows)))

(define (check-same seed label expected found)
  (unless (equal? expected found) (fail! label seed expected found)))

(define (check-one seed label expected found)
  (set! expected (if (list? expected) (near expected) expected))
  (set! found (if (list? found) (near found) found))
  (unless (equal? expected found)
    (if (and (list? expected) (list? found))
        (let ([a (without expected found)] [b (without found expected)])
          (fail! label seed (list (length expected) (head a)) (list (length found) (head b))))
        (fail! label seed expected found))))

(define (head l) (list-head l (min 3 (length l))))

(define counts (make-hashtable string-hash string=?))
(define (count! name) (hashtable-update! counts name (lambda (n) (+ n 1)) 0))

(define (run seed)
  (random-seed (+ 1 seed))
  (let* ([calendar (random-series)]
         [calendars (list calendar)]
         [all (instances calendar)]
         [before (listed calendar)])
    (when (pair? all)
      (let* ([n (length all)]
             [o (list-ref all (random n))]
             [id (rid-of o)]
             [o-row (list (value-text (ical-occurrence-recurrence-id o)) (seconds (ical-occurrence-start o))
                      (seconds (ical-occurrence-end o)) (ical-value (ical-occurrence-component o) "SUMMARY" ""))]
             [others (filter (lambda (r) (not (string=? (car r) (car o-row)))) before)])
        (count! "tried")
        ;; one instance: its title
        (let ([new (car (calendar/event:edit calendars id 'one (change '(title . "NEW")) stamp addresses))])
          (check-one seed "one title" (sorted (cons (list (car o-row) (cadr o-row) (caddr o-row) "NEW") others))
            (sorted (listed (again (list new))))))
        ;; one instance: moved
        (let-values ([(start end) (moved-times o (pick 3600 86400 -86400 0 7200))])
          (let* ([new (car (calendar/event:edit calendars id 'one (change (cons 'start start) (cons 'end end)) stamp addresses))]
                 [rows (listed (again (list new)))])
            (check-one seed "one move" (sorted (cons (list (car o-row) (seconds start) (seconds end) (cadddr o-row)) others))
              (sorted rows))))
        ;; delete one
        (let ([new (calendar/event:delete-instance calendars id stamp addresses)])
          (check-one seed "one delete" (sorted others) (if new (sorted (listed (again new))) '())))
        ;; this and later ones
        (let-values ([(head tail) (calendar/event:split calendars id "new@x.example" stamp addresses)])
          (let ([head-rows (if head (listed (again head)) '())] [tail-rows (listed (again tail))])
            (check-one seed "split" (sorted before) (sorted (append head-rows tail-rows)))
            (check-one seed "splits?" (if head #t #f) (calendar/event:splits? calendars id))))
        ;; all: a new title
        (let* ([new (car (calendar/event:edit calendars id 'all (change '(title . "ALL")) stamp addresses))]
               [rows (listed (again (list new)))])
          (check-one seed "all title"
            (sorted (map (lambda (r) (list (car r) (cadr r) (caddr r)
                                       ;; One changed alone takes it too when it is the one acted on.
                                       (if (or (string=? "base" (cadddr r)) (and (changed-alone? o) (string=? (car r) (car o-row))))
                                           "ALL"
                                           (cadddr r))))
                      before))
            (sorted rows)))
        ;; all: moved
        (let ([step (pick 3600 -3600 86400 -86400 172800 -172800 604800 (* 40 86400) 93600 1800 (* -26 3600))])
          (let-values ([(start end) (moved-times o step)])
            (let ([step (step-made calendar o start)])
              (guard (c [(and (message-condition? c) (string=? (condition-message c) "Tuna cannot move all of them; change Repeat or move one"))
                         (count! (string-append "refused " (ical-recur->text calendar)))])
                (let* ([new (car (calendar/event:edit calendars id 'all (change (cons 'start start) (cons 'end end)) stamp addresses))]
                       [rows (listed (again (list new)))])
                  (count! "moved")
                  (check-one seed (format "all move ~a ~a" step (ical-recur->text calendar))
                    (sorted (map (lambda (r) (shifted calendar r step)) before))
                    (sorted (map (lambda (r) (list (car r) (cadr r) (cadddr r))) rows))))))))
        ;; this and later ones, moved
        (let-values ([(head tail) (calendar/event:split calendars id "new@x.example" stamp addresses)])
          (when head
            (let* ([rows-before (listed (again tail))]
                   [o (find (lambda (o) (string=? id (rid-of o))) (instances (car tail)))])
              (when o
                (let-values ([(start end) (moved-times o (pick 3600 86400 -3600 604800))])
                  (let ([step (step-made (car tail) o start)])
                    (guard (c [(refusal? c) #f])
                      (let ([new (calendar/event:edit tail id 'all (change (cons 'start start) (cons 'end end)) stamp addresses)])
                        (check-one seed (format "later move ~a" step)
                          (sorted (map (lambda (r) (shifted (car tail) r step)) rows-before))
                          (sorted (map (lambda (r) (list (car r) (cadr r) (cadddr r))) (listed (again new)))))))))))))
        ;; all: a longer length, the starts staying
        (unless (plain-date? (ical-occurrence-start o))
          (let ([end (instant->zoned-date-time (make-instant (+ (seconds (ical-occurrence-end o)) 1800) 0) utc)]
                [start (instant->zoned-date-time (make-instant (seconds (ical-occurrence-start o)) 0) utc)])
            (let ([new (car (calendar/event:edit calendars id 'all (change (cons 'start start) (cons 'end end)) stamp addresses))])
              (check-one seed "stretch: starts"
                (sorted (map (lambda (r) (list (car r) (cadr r) (cadddr r))) before))
                (sorted (map (lambda (r) (list (car r) (cadr r) (cadddr r))) (listed (again (list new)))))))))
        ;; all: a new rule
        (let* ([repeat (pick (calendar/words:make-repeat 'weekly 1 '((0 . 2)) '() #f #f)
                             (calendar/words:make-repeat 'daily 2 '() '() #f 5)
                             (calendar/words:make-repeat 'monthly 1 '((-1 . 5)) '() #f 4)
                             (calendar/words:make-repeat 'monthly 1 '() '(12) #f 4)
                             (calendar/words:make-repeat 'weekly 2 '((0 . 1) (0 . 4)) '() #f #f))]
               [new (calendar/event:edit calendars id 'all (change (cons 'rule repeat)) stamp addresses)]
               [read (calendar/event:repeat (list (again new)))])
          (check-same seed "new rule"
            (list (calendar/words:repeat-frequency repeat) (calendar/words:repeat-interval repeat)
              (calendar/words:repeat-days repeat) (calendar/words:repeat-month-days repeat))
            (and read (not (eq? read 'never))
                 (list (calendar/words:repeat-frequency read) (calendar/words:repeat-interval read)
                   (calendar/words:repeat-days read) (calendar/words:repeat-month-days read)))))
        ;; never again: the instance alone
        (let ([new (calendar/event:edit calendars id 'all (change '(rule . never)) stamp addresses)])
          (check-one seed "never" (list (list "" (seconds (ical-occurrence-start o)) (seconds (ical-occurrence-end o))
                                          (ical-value (ical-occurrence-component o) "SUMMARY" "")))
            (listed (again new))))
        ;; all day and back
        (let ([day (lambda (t) (if (plain-date? t) t (zoned-date-time->plain-date (instant->zoned-date-time (make-instant (seconds t) 0) utc))))])
          (guard (c [(refusal? c) #f])
            (if (plain-date? (ical-occurrence-start o))
                (let* ([d (ical-occurrence-start o)]
                       [at (lambda (h) (plain-date-time->zoned-date-time (make-plain-date-time (plain-date-year d) (plain-date-month d) (plain-date-day d) h 0) (time-zone "Europe/London")))]
                       [new (calendar/event:edit calendars id 'all (change (cons 'start (at 9)) (cons 'end (at 10))) stamp addresses)])
                  (check-one seed "to a time: count" (length before) (length (listed (again new)))))
                (let* ([wall (day-of-wall calendar (ical-occurrence-start o))]
                       [new (calendar/event:edit calendars id 'all (change (cons 'start wall) (cons 'end (plain-date-add wall (span [days 1])))) stamp addresses)])
                  ;; Two on one day are one day.
                  (unless (two-on-a-day? before)
                    (check-same seed "to whole days: count" (counted before) (counted (listed (again new)))))))))
        ;; another zone keeps the times of day
        (let-values ([(value tzid) (kind-of calendar)])
          ;; Two hours a clock change makes one are not two instances.
          (when (and tzid (not (plain-date? value)) (not (clocked? calendar)))
            (let ([new (calendar/event:edit calendars id 'all (change '(zone . "Europe/Oslo")) stamp addresses)])
              (check-same seed "another zone: count" (counted before) (counted (listed (again new)))))))
        ;; all: a title changed alone leaves every other line as it was
        (let ([new (calendar/event:edit calendars id 'all (change '(place . "there")) stamp addresses)])
          (check-same seed "a place leaves the other lines"
            (kept-lines (calendar/event:text calendars))
            (kept-lines (calendar/event:text new))))
        ;; delete later
        (let-values ([(head tail) (calendar/event:split calendars id "new@x.example" stamp addresses)])
          (when head
            (check-one seed "delete later" (sorted (filter (lambda (r) (string<? (car r) (car o-row))) before))
              (sorted (filter (lambda (r) (string<? (car r) (car o-row))) (listed (again head)))))))))))

(define (ical-recur->text calendar)
  (let ([rule (ical-value (car (ical-find-components calendar "VEVENT")) "RRULE")])
    (format "~a~a" (ical-recur-frequency rule)
      (cond [(pair? (ical-recur-by-day rule)) " byday"] [(pair? (ical-recur-by-month-day rule)) " bymonthday"] [else ""]))))

(define (kind-of calendar)
  (let ([start (ical-find-property (car (ical-find-components calendar "VEVENT")) "DTSTART")])
    (values (ical-property-value start) (ical-property-param start "TZID"))))

;; The walls of the series' clock and the instants they name.
(define (series-zone calendar)
  (let-values ([(value tzid) (kind-of calendar)])
    (and tzid (not (string=? tzid "Odd/Zone")) (time-zone tzid))))

(define (odd? calendar)
  (let-values ([(value tzid) (kind-of calendar)]) (equal? tzid "Odd/Zone")))

(define (instant-of calendar wall)
  (seconds (ical-property-time (make-ical-property "DTSTART" (ical-property-params (ical-find-property (car (ical-find-components calendar "VEVENT")) "DTSTART"))
                                  (plain-date-time-of wall)) calendar)))

(define (plain-date-time-of wall)
  (zoned-date-time->plain-date-time (instant->zoned-date-time (make-instant wall 0) utc)))

(define (wall-of calendar instant)
  (let-values ([(value tzid) (kind-of calendar)])
    (if tzid
        (let* ([off (lambda (wall) (- wall (instant-of calendar wall)))]
               [wall (+ instant (off instant))])
          (+ instant (off wall)))
        instant)))

(define (plain-wall t) (instant-seconds (zoned-date-time-instant (plain-date-time->zoned-date-time t utc))))

(define (step-made calendar o start)
  (if (plain-date? start)
      (- (plain-wall (date->midnight start)) (plain-wall (date->midnight (ical-occurrence-start o))))
      (- (wall-of calendar (seconds start)) (wall-of calendar (seconds (ical-occurrence-start o))))))

(define (day-of-wall calendar time)
  (let ([wall (plain-date-time-of (wall-of calendar (seconds time)))])
    (make-plain-date (plain-date-time-year wall) (plain-date-time-month wall) (plain-date-time-day wall))))

(define (refusal? c)
  (and (message-condition? c) (string=? (condition-message c) "Tuna cannot move all of them; change Repeat or move one")))

(define (date->midnight d) (make-plain-date-time (plain-date-year d) (plain-date-month d) (plain-date-day d) 0 0))

;; A row of the list moved by STEP seconds of the series' clock, as (id start title).
(define (shifted calendar row step)
  (let-values ([(value tzid) (kind-of calendar)])
    (cond
      [(plain-date? value)
       (let ([days (div step 86400)])
         (list (ymd (plain-date-add (compact->date (car row)) (span [days days])))
           (plain-date->iso8601 (plain-date-add (iso8601->date (cadr row)) (span [days days]))) (cadddr row)))]
      [else
       (let* ([id-wall (if (instant? value) (seconds-of (car row)) (plain-wall (iso8601->plain-date-time (dashed (car row)))))]
              [start-wall (if (instant? value) (cadr row) (wall-of calendar (cadr row)))]
              [slot? (= (cadr row) (if (instant? value) id-wall (instant-of calendar id-wall)))]
              [new-id (if (instant? value)
                          (value-text (make-instant (+ id-wall step) 0))
                          (value-text (plain-date-time-of (+ id-wall step))))]
              [wall (+ (if slot? id-wall start-wall) step)])
         (list new-id (if (instant? value) wall (instant-of calendar wall)) (cadddr row)))])))

(define (dashed text)
  (string-append (substring text 0 4) "-" (substring text 4 6) "-" (substring text 6 8) "T" (substring text 9 11) ":" (substring text 11 13) ":" (substring text 13 15)))

(define (compact->date text)
  (make-plain-date (string->number (substring text 0 4)) (string->number (substring text 4 6)) (string->number (substring text 6 8))))

(define (iso8601->date text)
  (make-plain-date (string->number (substring text 0 4)) (string->number (substring text 5 7)) (string->number (substring text 8 10))))

(define (seconds-of text)
  (instant-seconds (zoned-date-time-instant (plain-date-time->zoned-date-time (iso8601->plain-date-time (dashed text)) utc))))

(test "each operation on a series keeps every other instance as chez-ical lists it"
  (do ([seed 0 (+ seed 1)]) ((= seed 600))
    (guard (c [#t (fail! "raised" seed "" (call-with-string-output-port (lambda (p) (display-condition c p))))])
      (run seed)))
  (printf "~s\n" (vector->list (hashtable-keys counts)))
  (check-equal? '() failures))

(define (weekly start end)
  (list (make-calendar #f 'floating (list "BEGIN:VEVENT" "UID:s@x.example" "SUMMARY:base" start end "RRULE:FREQ=WEEKLY;COUNT=4" "END:VEVENT") '())))

(define (timed) (weekly "DTSTART;TZID=Europe/London:20270105T100000" "DTEND;TZID=Europe/London:20270105T110000"))

(define (dated) (weekly "DTSTART;VALUE=DATE:20270105" "DTEND;VALUE=DATE:20270106"))

(define (day d) (make-plain-date 2027 1 d))

(define (at d h)
  (plain-date-time->zoned-date-time (make-plain-date-time 2027 1 d h 0) (time-zone "Europe/London")))

(define (edited calendars instance scope . fields)
  (calendar/event:edit calendars instance scope (apply change fields) stamp addresses))

(define (from-to start end) (list (cons 'start start) (cons 'end end)))

;; The start, end and title of each instance, as the data read again shows it.
(define (shown calendars)
  (map (lambda (o) (list (seconds (ical-occurrence-start o)) (seconds (ical-occurrence-end o))
                     (ical-value (ical-occurrence-component o) "SUMMARY" "")))
    (instances (again calendars))))

(define (second-shown calendars) (cadr (shown calendars)))

(define (on start end) (list (seconds start) (seconds end) "base"))

(test "moving all of a series keeps an instance all day, or timed, that was made so by itself"
  (let ([all-day (apply edited (timed) "2027-01-12T10:00:00" 'one (from-to (day 12) (day 13)))]
        [at-three (apply edited (dated) "2027-01-12" 'one (from-to (at 12 15) (at 12 17)))])
    (check-equal? (on (day 12) (day 13))
      (second-shown (apply edited all-day "2027-01-05T10:00:00" 'all (from-to (at 5 11) (at 5 12)))))
    (check-equal? (on (at 13 15) (at 13 17))
      (second-shown (apply edited at-three "2027-01-05" 'all (from-to (day 6) (day 7)))))
    ;; Moved by the all-day one, the series stays timed.
    (check-equal? (list (on (at 6 10) (at 6 11)) (on (day 13) (day 14)))
      (list-head (shown (apply edited all-day "2027-01-12T10:00:00" 'all (from-to (day 13) (day 14)))) 2))))

(test "a duplicate of an instance moved or made all day does not repeat"
  (let ([all-day (apply edited (timed) "2027-01-12T10:00:00" 'one (from-to (day 12) (day 13)))])
    (check-equal? (list (on (day 12) (day 13)))
      (shown (calendar/event:duplicate all-day "2027-01-12T10:00:00" "d@x.example")))))

(test "a monthly series on the 30th is not moved before the 29th, which would add February"
  (let ([thirtieth (list (make-calendar #f 'date (list "BEGIN:VEVENT" "UID:s@x.example" "DTSTART;VALUE=DATE:20270130"
                                                   "DTEND;VALUE=DATE:20270131" "RRULE:FREQ=MONTHLY;BYMONTHDAY=30;COUNT=4" "END:VEVENT") '()))])
    (check-equal? #t
      (guard (c [(refusal? c) #t])
        (apply edited thirtieth "2027-01-30" 'all (from-to (day 23) (day 24)))
        #f))))

(test "all of them, said from an instance changed by itself, gives that one what was typed too"
  (let* ([alone (edited (timed) "2027-01-12T10:00:00" 'one (cons 'title "Alone"))]
         [longer (apply edited alone "2027-01-12T10:00:00" 'one (from-to (at 12 10) (at 12 12)))]
         [renamed (edited longer "2027-01-12T10:00:00" 'all (cons 'title "Renamed"))]
         [stretched (apply edited renamed "2027-01-12T10:00:00" 'all (from-to (at 12 10) (at 12 13)))])
    (check-equal? (list (seconds (at 12 10)) (seconds (at 12 13)) "Renamed") (second-shown stretched))))
