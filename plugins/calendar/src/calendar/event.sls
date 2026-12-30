#!tuna
(plugin (calendar event))
(import (calendar words) (ical) (datetime))

;; A rule by the second would fill memory.
(define %most-instances 1000)

(define %utc (time-zone "UTC"))

(define (parse bytes)
  "Returns the calendars of the iCalendar data BYTES."
  (ical-read bytes))

;; Line ends are kept as LF, and CalDAV's CRLF is put back as it is sent.
(define (%without-cr bytes)
  (let-values ([(port take) (open-bytevector-output-port)])
    (let ([n (bytevector-length bytes)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n) (take))
        (unless (and (fx= (bytevector-u8-ref bytes i) 13) (fx< (fx+ i 1) n) (fx= (bytevector-u8-ref bytes (fx+ i 1)) 10))
          (put-u8 port (bytevector-u8-ref bytes i)))))))

(define (text calendars)
  "Returns CALENDARS as iCalendar data with LF line ends."
  (%without-cr (ical->bytevector calendars)))

(define (%events calendar) (ical-find-components calendar "VEVENT"))

(define (%all-events calendars) (apply append (map %events calendars)))

(define (%master calendars)
  (let ([events (%all-events calendars)])
    (and (pair? events)
         (or (find (lambda (e) (not (ical-find-property e "RECURRENCE-ID"))) events) (car events)))))

(define (uid calendars)
  "Returns the UID of the event in CALENDARS, or #f."
  (let ([master (%master calendars)])
    (and master (ical-value master "UID"))))

(define %most-title 1000)
(define %most-notes 100000)

;; A character that moves text or changes its direction shows a title other
;; than it is, and a newline breaks the line it stands in.
(define (%control? c lines?)
  (let ([n (char->integer c)])
    (cond
      [(char=? c #\newline) (not lines?)]
      [else (or (< n 32) (<= 127 n 159) (<= #x2028 n #x202E) (<= #x2066 n #x2069))])))

(define (%cleaned text most lines?)
  (let* ([n (min most (string-length text))]
         [out (make-string n)])
    (do ([i 0 (fx+ i 1)]) ((fx= i n) out)
      (let ([c (string-ref text i)])
        (string-set! out i (if (%control? c lines?) #\space c))))))

(define (clean text)
  "Returns TEXT, which another program wrote, as one line fit to show."
  (%cleaned text %most-title #f))

(define (title component) (clean (ical-value component "SUMMARY" "")))
(define (place component) (clean (ical-value component "LOCATION" "")))
(define (notes component) (%cleaned (ical-value component "DESCRIPTION" "") %most-notes #t))

(define %zones (make-hashtable string-hash string=?))

(define (%lookup name)
  (guard (c [(not (warning-only? c)) #f]) (time-zone name)))

;; Some programs write "/their.org/version/Europe/Oslo".
(define (%suffixes name)
  (let loop ([i (- (string-length name) 1)] [slashes 0] [found '()])
    (cond
      [(or (< i 0) (= slashes 3)) found]
      [(char=? (string-ref name i) #\/)
       (let ([slashes (+ slashes 1)])
         (loop (- i 1) slashes
           (if (>= slashes 2) (cons (substring name (+ i 1) (string-length name)) found) found)))]
      [else (loop (- i 1) slashes found)])))

(define (known-zone name)
  "Returns the time zone this computer knows by NAME, or #f."
  (let ([known (hashtable-ref %zones name 'new)])
    (if (eq? known 'new)
        (let ([zone (or (%lookup name)
                        (and (fx> (string-length name) 0) (char=? (string-ref name 0) #\/)
                             (exists %lookup (%suffixes name))))])
          (hashtable-set! %zones name zone)
          zone)
        known)))

(define (defines-zone? calendars name)
  "Returns whether CALENDARS carry a definition of the zone NAME, which its times are then read by."
  (exists (lambda (calendar)
            (exists (lambda (z) (equal? name (ical-value z "TZID"))) (ical-find-components calendar "VTIMEZONE")))
    calendars))

(define (zone-name component)
  "Returns the name of the time zone COMPONENT's start is written in, or #f."
  (let ([start (ical-find-property component "DTSTART")])
    (and start (ical-property-param start "TZID"))))

(define (shown-title component)
  "Returns the title of COMPONENT, or (No title) for an empty one."
  (let ([title (title component)])
    (if (string=? "" title) "(No title)" title)))

(define (summary calendars)
  "Returns the title the event in CALENDARS is shown by."
  (let ([master (%master calendars)])
    (if master (shown-title master) "(No title)")))

(define (search-words calendars)
  "Returns every title and place in CALENDARS, for search."
  (fold-left (lambda (words event)
               (string-append words (title event) "\n" (place event) "\n"))
    "" (%all-events calendars)))

(define (new-uid)
  "Returns a UID no other event has."
  (call-with-port (open-file-input-port "/dev/urandom")
    (lambda (port)
      (let ([bytes (get-bytevector-n port 16)])
        (fold-left (lambda (text byte) (string-append text (if (< byte 16) "0" "") (number->string byte 16)))
          "" (bytevector->u8-list bytes))))))

(define (first-date calendars zone)
  "Returns the date in ZONE on which the event of CALENDARS first shows, or #f."
  (let-values ([(found expanded?) (occurrences calendars (make-plain-date 1 1 1) (make-plain-date 9998 1 1) zone)])
    (and (pair? found)
         (let ([start (occurrence-start (car found))])
           (if (plain-date? start) start (zoned-date-time->plain-date start))))))

(define (new uid stamp title place start end)
  "Returns the calendars of one event with UID, made at the instant STAMP, from START to END, two plain dates or two zoned date-times."
  (let* ([property (lambda (name value) (make-ical-property name value))]
         [zone (and (zoned-date-time? start) (zoned-date-time-time-zone start))]
         [event (make-ical-component "VEVENT"
                  (append (list (property "UID" uid) (property "DTSTAMP" stamp) (property "SUMMARY" title))
                    (if (string=? place "") '() (list (property "LOCATION" place)))
                    (list (property "DTSTART" start) (property "DTEND" end)))
                  '())]
         ;; UTC times are written as such, so they need no zone.
         [zones (if (or (not zone) (member (time-zone-name zone) '(#f "UTC" "Etc/UTC")))
                    '()
                    (list (ical-vtimezone zone (zoned-date-time-year start) (zoned-date-time-year end))))])
    (list (make-ical-component "VCALENDAR"
            (list (property "VERSION" "2.0") (property "PRODID" "-//Tuna//calendar//EN"))
            (append zones (list event))))))

(define (%years calendar component)
  (map (lambda (name)
         (let ([property (ical-find-property component name)])
           (and property
                (let ([time (ical-property-time property calendar)])
                  (cond [(plain-date? time) (plain-date-year time)]
                        [(zoned-date-time? time) (zoned-date-time-year time)]
                        [(plain-date-time? time) (plain-date-time-year time)]
                        [else (zoned-date-time-year (instant->zoned-date-time time %utc))])))))
    '("DTSTART" "DTEND")))

(define (%written-as name property calendar time)
  (let ([old (ical-property-value property)] [params (ical-property-params property)])
    (make-ical-property name params
      (cond
        [(plain-date? old) time]
        [(plain-date-time? old)
         ;; A zone the file defines is read only at single instants, so its
         ;; wall is found through them.
         (if (zoned-date-time? (ical-property-time property calendar))
             (%wall->date-time (%wall-at (%make-form calendar 'zoned params) (instant-seconds (zoned-date-time-instant time))))
             (zoned-date-time->plain-date-time time))]
        [else (zoned-date-time-instant time)]))))

(define-record-type (occurrence %make-occurrence occurrence?)
  (sealed #t)
  (fields (immutable start occurrence-start) (immutable end occurrence-end) (immutable component occurrence-component)
          (immutable instance occurrence-instance)))

(define (%shown time zone)
  (cond
    [(plain-date? time) time]
    [(plain-date-time? time) (plain-date-time->zoned-date-time time zone)]
    [(zoned-date-time? time) (zoned-date-time-with-time-zone time zone)]
    [else (instant->zoned-date-time time zone)]))

(define (%instance-text id)
  (cond
    [(not id) ""]
    [(plain-date? id) (plain-date->iso8601 id)]
    [(plain-date-time? id) (plain-date-time->iso8601 id)]
    [(zoned-date-time? id) (instant->iso8601 (zoned-date-time-instant id))]
    [else (instant->iso8601 id)]))

(define (%expand calendars from to zone)
  (let ([next (ical-occurrence-generator calendars from to zone)])
    (let loop ([n 0] [out '()])
      (let ([o (and (fx< n %most-instances) (next))])
        (if o
            (loop (fx+ n 1)
              (cons (%make-occurrence (%shown (ical-occurrence-start o) zone) (%shown (ical-occurrence-end o) zone)
                      (ical-occurrence-component o) (%instance-text (ical-occurrence-recurrence-id o)))
                out))
            (reverse out))))))

(define (%without-rules calendar)
  (make-ical-component (ical-component-name calendar)
    (ical-component-properties (ical-remove-properties calendar "CALSCALE"))
    (map (lambda (c)
           (if (string=? (ical-component-name c) "VEVENT") (ical-remove-properties c "RRULE") c))
      (ical-component-components calendar))))

(define (occurrences calendars from to zone)
  "Returns the occurrences that touch the span from FROM to TO, plain dates, in ZONE, and #f when a rule could not be expanded, which leaves only the dates it lists."
  (guard (c [(ical-unsupported-error? c) (values (%expand (map %without-rules calendars) from to zone) #f)])
    (values (%expand calendars from to zone) #t)))

(define (repeats? calendars occurrence)
  "Returns whether OCCURRENCE is one of a series."
  (or (not (string=? "" (occurrence-instance occurrence)))
      (let ([master (%master calendars)])
        (and master (or (ical-find-property master "RRULE") (ical-find-property master "RDATE")) #t))))

(define (%address value)
  (let ([text (string-downcase value)])
    (if (and (fx>= (string-length text) 7) (string=? "mailto:" (substring text 0 7)))
        (substring text 7 (string-length text))
        text)))

(define (answer component addresses)
  "Returns how you answered the event of COMPONENT, your addresses being ADDRESSES: accepted, tentative, unanswered or declined, or #f when you are not invited and it is not tentative."
  (let ([mine (find (lambda (p)
                      (and (string? (ical-property-value p)) (member (%address (ical-property-value p)) addresses)))
                (ical-find-properties component "ATTENDEE"))])
    (if mine
        (let ([status (ical-property-param mine "PARTSTAT")])
          (cond
            [(not status) 'unanswered]
            [(string-ci=? status "ACCEPTED") 'accepted]
            [(string-ci=? status "TENTATIVE") 'tentative]
            [(string-ci=? status "DECLINED") 'declined]
            [else 'unanswered]))
        (let ([status (ical-value component "STATUS")])
          (and status (string-ci=? status "TENTATIVE") 'tentative)))))

(define (repeating? calendars)
  "Returns whether the event of CALENDARS is a series, or a changed instance of one."
  (exists (lambda (component)
            (exists (lambda (name) (and (ical-find-property component name) #t))
              '("RRULE" "RDATE" "EXDATE" "RECURRENCE-ID")))
    (%all-events calendars)))

(define (guests calendars addresses)
  "Returns the addresses of the others who are invited to the event of CALENDARS or organise it, your addresses being ADDRESSES."
  (fold-left
    (lambda (found component)
      (fold-left
        (lambda (found property)
          (let ([value (ical-property-value property)])
            (if (string? value)
                (let ([address (%address value)])
                  (if (or (member address addresses) (member address found)) found (append found (list address))))
                found)))
        found
        (append (ical-find-properties component "ORGANIZER") (ical-find-properties component "ATTENDEE"))))
    '() (%all-events calendars)))

(define (%uninvited component uid)
  (ical-set-property
    (ical-remove-properties (ical-remove-properties component "ORGANIZER") "ATTENDEE")
    (make-ical-property "UID" uid)))

(define (copy calendars uid)
  "Returns CALENDARS as another event, under UID and with nobody invited, so that sending it invites nobody."
  (map (lambda (calendar)
         (fold-left
           (lambda (calendar component)
             (ical-replace-component calendar component (%uninvited component uid)))
           calendar (%events calendar)))
    calendars))

(define (duplicate calendars instance uid)
  "Returns the calendars of another event under UID, with nobody invited, holding what the instance INSTANCE of CALENDARS has: its own fields and, of a series, the series' rule, started at it."
  (let ([calendar (car calendars)])
    (if (not (series? calendars))
        (copy calendars uid)
        (let* ([master (%master calendars)]
               [form (%form-of calendar master)]
               [found (%found calendar instance)]
               [component (occurrence-component found)]
               [wall (%id-wall form instance)]
               [changed? (not (eq? component master))]
               [plain (if (and changed? (= wall (%wall-of form component "RECURRENCE-ID")))
                          component
                          (%override-of calendar master component found))]
               ;; The rule need not name the day of an instance moved or made
               ;; all day or timed, so its copy does not repeat.
               [once? (and changed?
                           (not (and (eq? (eq? (%form-kind form) 'date) (plain-date? (ical-value plain "DTSTART")))
                                     (= wall (%wall-of form plain "DTSTART")))))]
               [rule (and (not once?) (ical-find-property master "RRULE"))]
               [plain (ical-remove-properties plain "RECURRENCE-ID")]
               [plain (%uninvited plain uid)]
               [events (append (remp (lambda (c) (string=? "VEVENT" (ical-component-name c))) (ical-component-components calendar))
                         (list (if rule (ical-add-property plain rule) plain)))])
          (list (make-ical-component "VCALENDAR" (ical-component-properties calendar) events))))))

(define (day-number date)
  "Returns the days from 1970-01-01 to the plain date DATE."
  (fxdiv (instant-seconds (zoned-date-time-instant (plain-date->zoned-date-time date %utc))) 86400))

(define (%time-day time)
  (cond
    [(plain-date? time) (day-number time)]
    [(plain-date-time? time) (day-number (make-plain-date (plain-date-time-year time) (plain-date-time-month time)
                                           (plain-date-time-day time)))]
    [(zoned-date-time? time) (fxdiv (instant-seconds (zoned-date-time-instant time)) 86400)]
    [else (fxdiv (instant-seconds time) 86400)]))

(define (%until-day rule)
  (let ([until (ical-recur-until rule)])
    (and until (%time-day until))))

(define (%component-days calendar component)
  (let* ([rules (ical-find-properties component "RRULE")]
         [alone (make-ical-component "VCALENDAR" (ical-component-properties calendar)
                  (append (ical-find-components calendar "VTIMEZONE")
                    (list (ical-remove-properties (ical-remove-properties component "RRULE") "RECURRENCE-ID"))))]
         [found (%expand (list (%without-rules alone)) (make-plain-date 1 1 1) (make-plain-date 9998 1 1) %utc)]
         [first (apply min (map (lambda (o) (%time-day (occurrence-start o))) found))]
         [last (apply max (map (lambda (o) (%time-day (occurrence-end o))) found))]
         [span (fx- last first)]
         [range (ical-find-property component "RECURRENCE-ID")])
    (cond
      ;; A change to this and later instances moves them by any amount.
      [(and range (ical-property-param range "RANGE")) (values first #f)]
      [(null? rules) (values first last)]
      [else
       (let ([untils (map (lambda (p) (and (ical-recur? (ical-property-value p)) (%until-day (ical-property-value p)))) rules)])
         (if (for-all values untils)
             (values first (fxmax last (fx+ span (apply max untils))))
             (values first #f)))])))

(define (touched-days calendars)
  "Returns the first and last days since 1970 that CALENDARS can show on, each a day wider than the event, since the shown zone can differ; #f as the last for a series without end."
  (guard (c [(not (warning-only? c)) (values (least-fixnum) #f)])
    (let loop ([events (apply append (map (lambda (cal) (map (lambda (e) (cons cal e)) (%events cal))) calendars))]
               [first (greatest-fixnum)] [last (least-fixnum)])
      (if (null? events)
          (values (fx- first 1) (and last (fx+ last 1)))
          (let-values ([(a b) (%component-days (car (car events)) (cdr (car events)))])
            (loop (cdr events) (fxmin first a) (and last b (fxmax last b))))))))

;;; Series

;; A series' times are walls: seconds since 1970 on the clock the series is
;; written in, a date being its midnight. Shifting them keeps the time of day
;; through a clock change.

(define %day 86400)

(define (%date->wall date) (* %day (day-number date)))

(define (%wall->date wall)
  (plain-date-add (make-plain-date 1970 1 1) (span [days (fxdiv wall %day)])))

(define (%date-time->wall t)
  (+ (%date->wall (make-plain-date (plain-date-time-year t) (plain-date-time-month t) (plain-date-time-day t)))
     (* 3600 (plain-date-time-hour t)) (* 60 (plain-date-time-minute t)) (plain-date-time-second t)))

(define (%wall->date-time wall)
  (let ([date (%wall->date wall)] [second (fxmod wall %day)])
    (make-plain-date-time (plain-date-year date) (plain-date-month date) (plain-date-day date)
      (fxquotient second 3600) (fxremainder (fxquotient second 60) 60) (fxremainder second 60))))

(define (%recurring? component)
  (and (or (ical-find-property component "RRULE") (ical-find-property component "RDATE")) #t))

(define (series? calendars)
  "Returns whether the event of CALENDARS repeats, so that one of its instances can be changed alone."
  (let ([master (%master calendars)])
    (and master (not (ical-find-property master "RECURRENCE-ID")) (%recurring? master))))

;; How a series writes its times: the kind, date, utc, zoned or floating, and
;; the parameters its DTSTART has.
(define-record-type (%form %make-form %form?)
  (sealed #t)
  (fields calendar kind params))

(define (%form-of calendar component)
  (let* ([start (ical-find-property component "DTSTART")] [value (ical-property-value start)]
         [params (ical-property-params start)])
    (%make-form calendar
      (cond
        [(plain-date? value) 'date]
        [(instant? value) 'utc]
        [(ical-property-param start "TZID") 'zoned]
        [else 'floating])
      params)))

(define (%value form wall)
  (case (%form-kind form)
    [(date) (%wall->date wall)]
    [(utc) (make-instant wall 0)]
    [else (%wall->date-time wall)]))

(define (%property form name value)
  (make-ical-property name (%form-params form) value))

(define (%tzid params)
  (cond [(assoc "TZID" params) => cadr] [else #f]))

;; The instant, in seconds, a wall of a zoned series names.
(define (%instant-of form wall)
  (let ([time (ical-property-time (%property form "DTSTART" (%wall->date-time wall)) (%form-calendar form))])
    (if (zoned-date-time? time)
        (instant-seconds (zoned-date-time-instant time))
        wall)))

;; The zone may be one the file defines, which only chez-ical reads, so the
;; offset is found by trying.
(define (%wall-at form seconds)
  (case (%form-kind form)
    [(zoned)
     (let* ([wall (+ seconds (- seconds (%instant-of form seconds)))]
            [off (- seconds (%instant-of form wall))])
       (+ wall off))]
    [else seconds]))

(define (%time-wall form time)
  (cond
    [(plain-date? time) (%date->wall time)]
    [(eq? (%form-kind form) 'date)
     (%date->wall (if (zoned-date-time? time) (zoned-date-time->plain-date time) (plain-date-time-date time)))]
    [(plain-date-time? time) (%date-time->wall time)]
    [(memq (%form-kind form) '(utc zoned))
     (%wall-at form (instant-seconds (if (zoned-date-time? time) (zoned-date-time-instant time) time)))]
    [(zoned-date-time? time) (%date-time->wall (zoned-date-time->plain-date-time time))]
    [else (%date-time->wall (zoned-date-time->plain-date-time (instant->zoned-date-time time %utc)))]))

;; A wall written as the series writes it is taken as written, which a time
;; the clocks skip would not survive being turned to an instant and back.
(define (%property-walls form property)
  (let* ([value (ical-property-value property)] [items (if (list? value) value (list value))]
         [same? (equal? (ical-property-param property "TZID") (%tzid (%form-params form)))])
    (map (lambda (item)
           (let ([item (if (ical-period? item) (ical-period-start item) item)])
             (cond
               [(and (plain-date-time? item) same?) (%date-time->wall item)]
               [else (%time-wall form (ical-property-time
                                        (make-ical-property "DTSTART" (ical-property-params property) item)
                                        (%form-calendar form)))])))
      items)))

(define (%wall-of form component name)
  (let ([property (ical-find-property component name)])
    (and property (car (%property-walls form property)))))

(define (%id-wall form instance)
  (let ([n (string-length instance)])
    (cond
      [(= n 10) (%date->wall (iso8601->plain-date instance))]
      [(char=? #\Z (string-ref instance (- n 1))) (%wall-at form (instant-seconds (iso8601->instant instance)))]
      [else (%date-time->wall (iso8601->plain-date-time instance))])))

;; Far enough for a daily series of two centuries.
(define %most-walked 100000)

(define (%walk calendar)
  "Returns a procedure giving, one a call, the instances of CALENDAR, and #f past the last."
  (let ([next (ical-occurrence-generator (list calendar) (make-plain-date 1 1 1) (make-plain-date 9998 1 1) %utc)] [n 0])
    (lambda ()
      (and (< n %most-walked)
           (let ([o (next)])
             (set! n (+ n 1))
             o)))))

(define (%found calendar instance)
  "Returns the instance of CALENDAR whose recurrence id reads INSTANCE, or #f."
  (let ([next (%walk calendar)])
    (let loop ()
      (let ([o (next)])
        (and o
             (if (string=? instance (%instance-text (ical-occurrence-recurrence-id o)))
                 (%make-occurrence (ical-occurrence-start o) (ical-occurrence-end o) (ical-occurrence-component o) instance)
                 (loop)))))))

(define (instance calendars instance zone)
  "Returns the occurrence of CALENDARS that INSTANCE names, shown in ZONE, or #f when it is gone; \"\" names an event that does not repeat."
  (let ([o (and (pair? calendars) (%found (car calendars) instance))])
    (and o (%make-occurrence (%shown (occurrence-start o) zone) (%shown (occurrence-end o) zone) (occurrence-component o)
             (occurrence-instance o)))))

(define (%overrides calendar)
  (filter (lambda (c) (ical-find-property c "RECURRENCE-ID")) (%events calendar)))

(define (%override-at form calendar wall)
  (find (lambda (c) (= wall (%wall-of form c "RECURRENCE-ID"))) (%overrides calendar)))

(define (%ranged? component)
  (let ([id (ical-find-property component "RECURRENCE-ID")])
    (and id (let ([range (ical-property-param id "RANGE")]) (and range (string-ci=? range "THISANDFUTURE"))))))

(define %instance-only '("RRULE" "RDATE" "EXDATE" "EXRULE" "DTSTART" "DTEND" "DURATION" "RECURRENCE-ID"))

;; Where the occurrence O of the series MASTER stands, as start and end values
;; written the way COMPONENT writes its own.
(define (%times-of calendar master o)
  (let* ([form (%form-of calendar master)]
         [end-property (or (ical-find-property master "DTEND") (ical-find-property master "DTSTART"))])
    (if (eq? (%form-kind form) 'date)
        (values (occurrence-start o) (occurrence-end o))
        (let ([as (lambda (time property)
                    (if (plain-date? time)
                        time
                        (ical-property-value (%written-as "DTSTART" property calendar
                                               (if (zoned-date-time? time) time (%shown time %utc))))))])
          (values (as (occurrence-start o) (ical-find-property master "DTSTART"))
            (as (occurrence-end o) end-property))))))

(define (%override-of calendar master source o)
  "Returns a changed instance of the series MASTER for the occurrence O, holding what SOURCE has."
  (let*-values ([(form) (%form-of calendar master)]
                [(start end) (%times-of calendar master o)])
    (let* ([bare (fold-left ical-remove-properties source %instance-only)]
           [params (remp (lambda (p) (string=? (car p) "RANGE")) (%form-params form))]
           [start-params (%form-params form)]
           [end-property (ical-find-property master "DTEND")]
           [end-params (if end-property (ical-property-params end-property) start-params)])
      (%ending calendar
        (fold-left ical-add-property bare
          (list (make-ical-property "RECURRENCE-ID" params (%value form (%id-wall form (occurrence-instance o))))
                (make-ical-property "DTSTART" start-params start)
                (make-ical-property "DTEND" end-params end)))
        (occurrence-end o)))))

(define (%next-under form calendar range after)
  (let ([next (%walk calendar)])
    (let loop ()
      (let ([o (next)])
        (and o
             (if (and (eq? (ical-occurrence-component o) range) (ical-occurrence-recurrence-id o)
                      (> (%time-wall form (ical-occurrence-recurrence-id o)) after))
                 (%make-occurrence (ical-occurrence-start o) (ical-occurrence-end o) range
                   (%instance-text (ical-occurrence-recurrence-id o)))
                 (loop)))))))

;; A change to this and later instances starts at its own, so what it gives
;; the later ones is moved to the next before that one is changed alone.
(define (%pinned calendar master wall)
  (let* ([form (%form-of calendar master)] [override (%override-at form calendar wall)])
    (if (not (and override (%ranged? override)))
        calendar
        (let* ([next (%next-under form calendar override wall)]
               [plain (make-ical-component "VEVENT"
                        (map (lambda (p)
                               (if (string=? "RECURRENCE-ID" (ical-property-name p))
                                   (make-ical-property "RECURRENCE-ID"
                                     (remp (lambda (q) (string=? (car q) "RANGE")) (ical-property-params p))
                                     (ical-property-value p))
                                   p))
                          (ical-component-properties override))
                        (ical-component-components override))]
               [calendar (ical-replace-component calendar override plain)])
          (if next
              (let* ([o (%override-of calendar master override next)]
                     [id (ical-find-property o "RECURRENCE-ID")])
                (ical-add-component calendar
                  (ical-set-property o
                    (make-ical-property "RECURRENCE-ID"
                      (append (ical-property-params id) '(("RANGE" "THISANDFUTURE")))
                      (ical-property-value id)))))
              calendar)))))

(define (%with-override calendar instance)
  "Returns CALENDAR with a changed instance of its own for INSTANCE, and that component."
  (let* ([master (%master (list calendar))] [form (%form-of calendar master)]
         [wall (%id-wall form instance)]
         [calendar (%pinned calendar master wall)]
         [old (%override-at form calendar wall)])
    (if old
        (values calendar old)
        (let* ([o (%found calendar instance)]
               [override (%override-of calendar master (occurrence-component o) o)])
          (values (ical-add-component calendar override) override)))))

(define (slot calendars component)
  "Returns the changed instance the series of CALENDARS would have where COMPONENT, a changed instance, stands, holding what the series holds there, or #f when it has no instance there."
  (and (series? calendars)
       (ical-find-property component "RECURRENCE-ID")
       (let* ([calendar (car calendars)] [master (%master calendars)] [form (%form-of calendar master)]
              [wall (%wall-of form component "RECURRENCE-ID")]
              [plain (make-ical-component "VCALENDAR" (ical-component-properties calendar)
                       (cons master (ical-find-components calendar "VTIMEZONE")))]
              [next (%walk plain)])
         (let loop ()
           (let ([o (next)])
             (and o
                  (let ([at (%time-wall form (ical-occurrence-recurrence-id o))])
                    (cond
                      [(= at wall)
                       (%override-of calendar master master
                         (%make-occurrence (ical-occurrence-start o) (ical-occurrence-end o) master
                           (%instance-text (ical-occurrence-recurrence-id o))))]
                      [(< at wall) (loop)]
                      [else #f]))))))))

;;; Changing

(define (%organizer? component addresses)
  (let ([organizer (ical-value component "ORGANIZER")])
    (or (not organizer) (and (member (%address organizer) addresses) #t))))

;; SEQUENCE counts the changes of time, which only the organiser makes (RFC
;; 5545 section 3.8.7.4).
(define (%stamped component stamp addresses time?)
  (let* ([component (ical-set-property component (make-ical-property "DTSTAMP" stamp))]
         [component (ical-set-property component (make-ical-property "LAST-MODIFIED" stamp))])
    (if (and time? (%organizer? component addresses))
        (ical-set-property component (make-ical-property "SEQUENCE" (+ 1 (ical-value component "SEQUENCE" 0))))
        component)))

(define (%with-text component name text)
  (cond
    [(not text) component]
    [(string=? text "") (ical-remove-properties component name)]
    [else (ical-set-property component (make-ical-property name text))]))

;; What a change says, each #f for what stays as it is. START and END are two
;; plain dates, the end after the last day, or two zoned or plain date-times,
;; written in ZONE when it is given. RULE is a repeat of calendar/words or
;; never.
(define-record-type (change make-change change?)
  (sealed #t)
  (fields (immutable title change-title) (immutable place change-place) (immutable notes change-notes)
          (immutable start change-start) (immutable end change-end) (immutable zone change-zone)
          (immutable rule change-rule)))

(define (%fields component change)
  (%with-text (%with-text (%with-text component "SUMMARY" (change-title change)) "LOCATION" (change-place change))
    "DESCRIPTION" (change-notes change)))

(define (%field-changed? before after name)
  (not (equal? (ical-value before name) (ical-value after name))))

;; A changed instance keeps what it changed alone; what it has as the series
;; had it follows the series.
(define (%following override before after)
  (fold-left
    (lambda (override name)
      (if (and (%field-changed? before after name)
               (equal? (ical-value override name) (ical-value before name)))
          (let ([property (ical-find-property after name)])
            (if property
                (ical-set-property override property)
                (ical-remove-properties override name)))
          override))
    override '("SUMMARY" "LOCATION" "DESCRIPTION")))

(define (%zoned time zone)
  (if (zoned-date-time? time) (zoned-date-time-with-time-zone time (time-zone zone)) time))

(define (%utc-zone? name) (member name '("UTC" "Etc/UTC")))

(define (%time-property name time zone)
  (make-ical-property name (if (and zone (zoned-date-time? time)) (%zoned time zone) time)))

(define (%retimed calendar component start end zone)
  (let* ([old (ical-find-property component "DTSTART")]
         [old-end (or (ical-find-property component "DTEND") old)]
         [bare (ical-remove-properties component "DURATION")]
         [keeps? (and (not zone) old (not (plain-date? (ical-property-value old))) (not (plain-date? start)))]
         [from (if keeps? (%written-as "DTSTART" old calendar start) (%time-property "DTSTART" start zone))]
         [to (if keeps? (%written-as "DTEND" old-end calendar end) (%time-property "DTEND" end zone))])
    (%ending calendar (ical-set-property (ical-set-property bare from) to) end)))

;; A local time that comes twice means its first, so an end at the second is
;; said as a length.
(define (%ending calendar component end)
  (let* ([property (ical-find-property component "DTEND")]
         [read (and (zoned-date-time? end) (ical-property-time property calendar))])
    (if (or (not (zoned-date-time? read))
            (= (instant-seconds (zoned-date-time-instant read)) (instant-seconds (zoned-date-time-instant end))))
        component
        (let ([seconds (- (instant-seconds (zoned-date-time-instant end))
                          (instant-seconds (zoned-date-time-instant
                                             (ical-property-time (ical-find-property component "DTSTART") calendar))))])
          (ical-add-property (ical-remove-properties component "DTEND")
            (make-ical-property "DURATION"
              (make-span 0 0 0 0 (quotient seconds 3600) (remainder (quotient seconds 60) 60) (remainder seconds 60) 0 0 0)))))))

;; A definition of a zone the database names covers only the years it was
;; written for, so one is added for a zone the change brought, and one that
;; the event moved past is written again.
(define (%covered before calendar)
  (fold-left
    (lambda (calendar component)
      (fold-left
        (lambda (calendar name)
          (let* ([property (ical-find-property component name)]
                 [tzid (and property (ical-property-param property "TZID"))]
                 [zone (and tzid (%lookup tzid))])
            ;; A time the change left is read as it was.
            (if (or (not zone) (exists (lambda (c) (equal? property (ical-find-property c name))) (%events before)))
                calendar
                (let* ([definition (find (lambda (z) (equal? tzid (ical-value z "TZID")))
                                     (ical-find-components calendar "VTIMEZONE"))]
                       [had (filter (lambda (c) (exists (lambda (n) (let ([p (ical-find-property c n)]) (and p (equal? tzid (ical-property-param p "TZID"))))) '("DTSTART" "DTEND")))
                              (%events before))]
                       [years (append (%years calendar component)
                                (apply append (map (lambda (c) (%years before c)) had)))]
                       [years (filter values years)])
                  (cond
                    [(null? years) calendar]
                    [(not definition)
                     (if (pair? had)
                         calendar
                         (ical-add-component calendar (ical-vtimezone zone (apply min years) (apply max years))))]
                    [(apply = years) calendar]
                    [else (ical-replace-component calendar definition
                            (ical-vtimezone zone (apply min years) (apply max years)))])))))
        calendar '("DTSTART" "DTEND")))
    calendar (%events calendar)))

(define (%changed-events calendar changed stamp addresses time?)
  (fold-left
    (lambda (calendar component)
      (ical-replace-component calendar component (%stamped component stamp addresses time?)))
    calendar changed))

(define (%single calendar change stamp addresses)
  "Returns CALENDAR, whose event does not repeat, with CHANGE made to it."
  (let* ([original calendar]
         [start (change-start change)]
         [rule (change-rule change)]
         [calendar
          (fold-left
            (lambda (calendar component)
              (let* ([new (%fields component change)]
                     [new (if start (%retimed calendar new start (change-end change) (change-zone change)) new)]
                     [new (if (and (not start) (change-zone change)) (%rezoned calendar new (change-zone change)) new)]
                     [new (%stamped new stamp addresses
                            (or start (change-zone change) (and rule (not (eq? rule 'never)))))])
                (ical-replace-component calendar component new)))
            calendar (%events calendar))])
    (if (and rule (not (eq? rule 'never)))
        (%with-rule original calendar rule)
        (%covered original calendar))))

;; A new zone keeps the time of day it is written at.
(define (%rezoned calendar component zone)
  (let ([start (ical-find-property component "DTSTART")])
    (if (or (not start) (plain-date? (ical-property-value start)))
        component
        (fold-left
          (lambda (component name)
            (let ([property (ical-find-property component name)])
              (if (not property)
                  component
                  (let* ([there (ical-property-time property calendar)]
                         [wall (if (zoned-date-time? there) (zoned-date-time->plain-date-time there) there)])
                    (ical-set-property component
                      (make-ical-property name
                        (if (%utc-zone? zone)
                            (instant->zoned-date-time (zoned-date-time-instant (plain-date-time->zoned-date-time wall (time-zone zone))) %utc)
                            (plain-date-time->zoned-date-time wall (time-zone zone)))))))))
          component '("DTSTART" "DTEND")))))

(define (%plain-weekdays? by-day) (for-all (lambda (d) (= 0 (car d))) by-day))

(define (%only-by rule . allowed)
  (for-all (lambda (part)
             (or (memq (car part) allowed) (null? ((cadr part) rule))))
    (list (list 'day ical-recur-by-day) (list 'month-day ical-recur-by-month-day) (list 'year-day ical-recur-by-year-day)
          (list 'week-number ical-recur-by-week-number) (list 'month ical-recur-by-month)
          (list 'position ical-recur-by-set-position))))

(define (%clocked? rule)
  (or (memq (ical-recur-frequency rule) '(secondly minutely hourly))
      (pair? (ical-recur-by-hour rule)) (pair? (ical-recur-by-minute rule)) (pair? (ical-recur-by-second rule))))

;; Whether every instance of RULE moves by the same step when the series does,
;; its start moving from the day FROM to the day TO, DAYS apart.
(define (%movable? rule from to days)
  (cond
    [(%clocked? rule) #f]
    [(= days 0) #t]
    [(%only-by rule)
     (case (ical-recur-frequency rule)
       [(monthly)
        (and (<= (plain-date-day from) 28) (<= (plain-date-day to) 28)
             (= (plain-date-month from) (plain-date-month to)) (= (plain-date-year from) (plain-date-year to)))]
       [(yearly) (%same-shift-every-year? from days)]
       [else #t])]
    [(and (memq (ical-recur-frequency rule) '(daily weekly)) (%only-by rule 'day) (%plain-weekdays? (ical-recur-by-day rule))) #t]
    [(and (eq? (ical-recur-frequency rule) 'monthly) (%only-by rule 'month-day))
     ;; A day past the 28th is missing from some months, which get one once
     ;; it moves before it.
     (let ([moved (lambda (d) (if (> d 0) (and (<= d 28) (<= 1 (+ d days) 28)) (and (<= -28 d) (<= -28 (+ d days) -1))))])
       (and (for-all moved (ical-recur-by-month-day rule))
            (= (plain-date-month from) (plain-date-month to)) (= (plain-date-year from) (plain-date-year to))))]
    [else #f]))

;; The same month and day after the move in a leap year as in another, so no
;; 29th of February stands between.
(define (%same-shift-every-year? from days)
  (let ([month (plain-date-month from)] [day (plain-date-day from)])
    (and (not (and (= month 2) (= day 29)))
         (let* ([at (lambda (year) (plain-date-add (make-plain-date year month day) (span [days days])))]
                [a (at 2027)] [b (at 2028)])
           (and (= (plain-date-month a) (plain-date-month b)) (= (plain-date-day a) (plain-date-day b))
                (not (and (= 2 (plain-date-month a)) (= 29 (plain-date-day a))))
                (= (- (plain-date-year a) 2027) (- (plain-date-year b) 2028)))))))

(define (%turn weekday days) (+ 1 (mod (+ (- weekday 1) days) 7)))

(define (%recur rule changes)
  (let ([part (lambda (name accessor) (cons name (cond [(assq name changes) => cdr] [else (accessor rule)])))])
    (make-ical-recur
      (list (part 'frequency ical-recur-frequency) (part 'until ical-recur-until) (part 'count ical-recur-count)
            (part 'interval ical-recur-interval) (part 'by-second ical-recur-by-second) (part 'by-minute ical-recur-by-minute)
            (part 'by-hour ical-recur-by-hour) (part 'by-day ical-recur-by-day) (part 'by-month-day ical-recur-by-month-day)
            (part 'by-year-day ical-recur-by-year-day) (part 'by-week-number ical-recur-by-week-number)
            (part 'by-month ical-recur-by-month) (part 'by-set-position ical-recur-by-set-position)
            (part 'week-start ical-recur-week-start) (part 'other ical-recur-other)))))

(define (%turned rule days)
  (%recur rule
    (list (cons 'by-day (map (lambda (d) (if (= 0 (car d)) (cons 0 (%turn (cdr d) days)) d)) (ical-recur-by-day rule)))
          (cons 'week-start (%turn (ical-recur-week-start rule) days))
          (cons 'by-month-day (map (lambda (d) (+ d days)) (ical-recur-by-month-day rule))))))

(define (%rule-walls form master rule)
  "Returns the walls of the instances RULE gives from the start of MASTER, at most 100,000, latest last."
  (let* ([calendar (%form-calendar form)]
         [alone (make-ical-component "VCALENDAR" (ical-component-properties calendar)
                  (append (ical-find-components calendar "VTIMEZONE")
                    (list (make-ical-component "VEVENT"
                            (list (ical-find-property master "UID") (ical-find-property master "DTSTART")
                                  (make-ical-property "RRULE" rule))
                            '()))))])
    (let ([next (%walk alone)])
      (let loop ([out '()])
        (let ([o (next)])
          (if o
              (loop (cons (%time-wall form (ical-occurrence-recurrence-id o)) out))
              (reverse out)))))))

(define (%until-value form wall)
  (case (%form-kind form)
    [(date) (%wall->date wall)]
    [(floating) (%wall->date-time wall)]
    [(utc) (make-instant wall 0)]
    [else (make-instant (%instant-of form wall) 0)]))

;; EXDATE and RDATE moved as the series is; a date that leaves out a whole day
;; of a timed series moves by days.
(define (%shifted-values from to shift days property)
  (let ([value (ical-property-value property)])
    (if (and (plain-date? (car value)) (not (eq? (%form-kind from) 'date)))
        (map (lambda (d) (plain-date-add d (span [days days]))) value)
        (map (lambda (item wall)
               (if (ical-period? item)
                   (let ([end (ical-period-end item)])
                     (make-ical-period (%value to (shift wall))
                       (if (span? end) end (%value to (+ (shift wall) (- (%end-wall from property item) wall))))))
                   (%value to (shift wall))))
          value (%property-walls from property)))))

(define (%end-wall form property period)
  (%time-wall form (ical-property-time
                     (make-ical-property "DTSTART" (ical-property-params property) (ical-period-end period))
                     (%form-calendar form))))

(define (%shift-list from to shift days component name)
  (fold-left
    (lambda (component property)
      (let* ([values (%shifted-values from to shift days property)]
             [date? (and (pair? values) (plain-date? (car values)))]
             [params (cond
                       [date? (if (eq? (%form-kind to) 'date) (%form-params to) '(("VALUE" "DATE")))]
                       [(and (pair? values) (ical-period? (car values)))
                        (append (%form-params to) '(("VALUE" "PERIOD")))]
                       [else (%form-params to)])])
        (ical-add-property component (make-ical-property name params values))))
    (ical-remove-properties component name)
    (ical-find-properties component name)))

;; How the master stands: the walls of its start and end, DTEND or what its
;; DURATION or lack of one makes of it.
(define (%master-length form master)
  (let* ([start (%wall-of form master "DTSTART")]
         [end (ical-find-property master "DTEND")]
         [duration (ical-value master "DURATION")])
    (cond
      [end (- (car (%property-walls form end)) start)]
      [duration (+ (* 7 %day (span-weeks duration)) (* %day (span-days duration)) (* 3600 (span-hours duration))
                   (* 60 (span-minutes duration)) (span-seconds duration))]
      [(eq? (%form-kind form) 'date) %day]
      [else 0])))

(define (%new-form calendar kind zone old)
  (cond
    [(eq? kind 'date) (%make-form calendar 'date '(("VALUE" "DATE")))]
    [zone (if (%utc-zone? zone)
              (%make-form calendar 'utc '())
              (%make-form calendar 'zoned (list (list "TZID" zone))))]
    [else old]))

;; The wall of TIME, a date or a date-time, in the series FORM writes.
(define (%given-wall form time)
  (cond
    [(plain-date? time) (%date->wall time)]
    [(plain-date-time? time) (%date-time->wall time)]
    [else
     (case (%form-kind form)
       [(utc) (instant-seconds (zoned-date-time-instant time))]
       [(floating) (%date-time->wall (zoned-date-time->plain-date-time time))]
       [(date) (%date->wall (zoned-date-time->plain-date time))]
       [else (%wall-at form (instant-seconds (zoned-date-time-instant time)))])]))

(define (%refused message . irritants)
  (raise (condition (make-error) (make-who-condition 'calendar) (make-format-condition)
           (make-message-condition message) (make-irritants-condition irritants))))

;; What a series moves by: the step of its walls, the days its start moves by,
;; and the kind it becomes.
(define-record-type (%move %make-move %move?)
  (sealed #t)
  (fields from to days seconds shift))

(define (%move-of calendar master instance change)
  "Returns how the series MASTER moves for CHANGE to its instance INSTANCE."
  (let* ([from (%form-of calendar master)]
         [start (change-start change)]
         [o (%found calendar instance)]
         ;; An instance made all day or timed by itself does not turn the
         ;; series when it is only moved.
         [kind (cond
                 [(or (not start) (eq? (plain-date? start) (plain-date? (occurrence-start o)))) (%form-kind from)]
                 [(plain-date? start) 'date]
                 [(eq? (%form-kind from) 'date) (if (change-zone change) 'zoned 'floating)]
                 [else (%form-kind from)])]
         [to (%new-form calendar kind (or (change-zone change)
                                          (and (not (plain-date? start)) (eq? (%form-kind from) 'date)
                                               (zoned-date-time? start)
                                               (time-zone-name (zoned-date-time-time-zone start))))
               from)]
         [kind (%form-kind to)]
         [master-start (%wall-of from master "DTSTART")]
         ;; Where it is shown, so that the step is the one the user made,
         ;; also for one a clock change has moved on from its slot.
         [current (%time-wall from (occurrence-start o))]
         [wanted (if start (%given-wall to start) current)]
         [seconds (- wanted current)]
         [days (- (fxdiv (+ master-start seconds) %day) (fxdiv master-start %day))]
         [shift
          (cond
            [(eq? (eq? (%form-kind from) 'date) (eq? kind 'date))
             (lambda (wall) (+ wall seconds))]
            ;; A kind that changes moves each by the days of the instance's
            ;; move, to its time of day, or to none.
            [(eq? kind 'date)
             (let ([by (- (fxdiv wanted %day) (fxdiv current %day))])
               (lambda (wall) (* %day (+ (fxdiv wall %day) by))))]
            [else
             (let ([by (- (fxdiv wanted %day) (fxdiv current %day))] [tod (fxmod wanted %day)])
               (lambda (wall) (+ (* %day (+ (fxdiv wall %day) by)) tod)))])])
    (%make-move from to (if (eq? (eq? (%form-kind from) 'date) (eq? kind 'date)) days (- (fxdiv wanted %day) (fxdiv current %day)))
      seconds shift)))

(define (%moves? move)
  (not (and (= 0 (%move-seconds move)) (equal? (%form-kind (%move-from move)) (%form-kind (%move-to move))))))

;; The end of a rule is an instant, which another zone's same wall is not.
(define (%rewritten? move)
  (or (%moves? move) (not (equal? (%form-params (%move-from move)) (%form-params (%move-to move))))))

(define (%shift-rule move master rule)
  (let* ([from (%move-from move)] [to (%move-to move)] [shift (%move-shift move)] [days (%move-days move)]
         [start (%wall-of from master "DTSTART")]
         [date-from (%wall->date start)] [date-to (%wall->date (shift start))])
    (unless (or (not (%moves? move)) (%movable? rule date-from date-to days))
      (%refused "Tuna cannot move all of them; change Repeat or move one"))
    (let* ([turned (if (= days 0) rule (%turned rule days))]
           [until (ical-recur-until rule)])
      (if (not until)
          turned
          (let* ([walls (%rule-walls from master rule)]
                 [last (if (null? walls) start (car (reverse walls)))])
            (%recur turned (list (cons 'until (%until-value to (shift last))))))))))

(define (%days-later property days)
  (let ([value (ical-property-value property)])
    (make-ical-property (ical-property-name property) (ical-property-params property)
      (cond
        [(plain-date? value) (plain-date-add value (span [days days]))]
        [(instant? value) (make-instant (+ (instant-seconds value) (* days %day)) 0)]
        [else (%wall->date-time (+ (%date-time->wall value) (* days %day)))]))))

(define (%shift-id move component)
  (let ([id (ical-find-property component "RECURRENCE-ID")] [to (%move-to move)])
    (if id
        (ical-set-property component
          (make-ical-property "RECURRENCE-ID"
            (append (%form-params to) (filter (lambda (p) (string=? "RANGE" (car p))) (ical-property-params id)))
            (%value to ((%move-shift move) (%wall-of (%move-from move) component "RECURRENCE-ID")))))
        component)))

;; Whether COMPONENT is all day in a timed series, or timed in one of whole
;; days, and stays so.
(define (%own-kind? move component)
  (let ([dates? (eq? (%form-kind (%move-from move)) 'date)])
    (and (eq? dates? (eq? (%form-kind (%move-to move)) 'date))
         (not (eq? dates? (plain-date? (ical-value component "DTSTART")))))))

(define (%shift-own-kind move component)
  (%shift-id move
    (fold-left
      (lambda (component name)
        (let ([property (ical-find-property component name)])
          (if property (ical-set-property component (%days-later property (%move-days move))) component)))
      component '("DTSTART" "DTEND"))))

(define (%shift-component move calendar component master stretched)
  "Returns COMPONENT of the series MASTER moved by MOVE; STRETCHED, when not #f, is the length in seconds or days the master now lasts."
  (let* ([from (%move-from move)] [to (%move-to move)] [shift (%move-shift move)] [days (%move-days move)]
         [master? (eq? component master)]
         [start (%wall-of from component "DTSTART")]
         [end (ical-find-property component "DTEND")]
         [end-wall (and end (car (%property-walls from end)))]
         [new-start (shift start)]
         [component
          (ical-set-property component (%property to "DTSTART" (%value to new-start)))]
         [component
          (cond
            [stretched
             (ical-set-property (ical-remove-properties component "DURATION")
               (%property to "DTEND" (%value to (+ new-start stretched))))]
            [end
             (let ([length (if (eq? (%form-kind from) (%form-kind to))
                               (- end-wall start)
                               (if (eq? (%form-kind to) 'date) %day 3600))])
               (ical-set-property component (%property to "DTEND" (%value to (+ new-start length)))))]
            [else component])]
         [component (%shift-id move component)])
    (if master?
        (let* ([component (%shift-list from to shift days component "EXDATE")]
               [component (%shift-list from to shift days component "RDATE")])
          component)
        component)))

;; A changed instance that was not moved keeps the series' length, as its time
;; was never its own.
(define (%follows-length? form component master)
  (let ([id (%wall-of form component "RECURRENCE-ID")] [start (%wall-of form component "DTSTART")])
    (and (= id start) (not (ical-find-property component "DURATION"))
         (ical-find-property component "DTEND")
         (= (- (car (%property-walls form (ical-find-property component "DTEND"))) start)
            (%master-length form master)))))

(define (%lasting form component length)
  "Returns COMPONENT lasting LENGTH, seconds or whole days, from where it starts."
  (ical-set-property (ical-remove-properties component "DURATION")
    (make-ical-property "DTEND"
      (ical-property-params (or (ical-find-property component "DTEND") (ical-find-property component "DTSTART")))
      (%value form (+ (%wall-of form component "DTSTART") length)))))

(define (%all-of calendar instance change stamp addresses)
  "Returns CALENDAR with CHANGE made to all of its series, seen from the instance INSTANCE."
  (let* ([master (%master (list calendar))]
         [move (%move-of calendar master instance change)]
         [from (%move-from move)] [to (%move-to move)]
         [o (%found calendar instance)]
         [length (and (change-end change)
                      (- (%given-wall to (change-end change)) (%given-wall to (change-start change))))]
         [old-length
          (let ([component (occurrence-component o)])
            (if (eq? component master)
                (%master-length from master)
                (- (%time-wall from (occurrence-end o)) (%time-wall from (occurrence-start o)))))]
         [own-kind? (%own-kind? move (occurrence-component o))]
         ;; The length of an instance of another kind says nothing of the
         ;; series'.
         [stretched
          (and length
               (not own-kind?)
               (not (= length (if (eq? (%form-kind from) (%form-kind to)) old-length -1)))
               length)]
         [rule (change-rule change)]
         [rewritten? (%rewritten? move)]
         [new-master
          (let* ([m (%fields master change)]
                 [rules (ical-find-properties m "RRULE")]
                 [m (if (and (pair? rules) (not rule) rewritten?)
                        (ical-add-property
                          (ical-remove-properties m "RRULE")
                          (make-ical-property "RRULE" (%shift-rule move master (ical-property-value (car rules)))))
                        m)])
            (cond
              [rewritten? (%shift-component move calendar m m stretched)]
              [stretched (%lasting from m stretched)]
              [else m]))]
         ;; What is not changed keeps its stamps too.
         [stamped (lambda (new old time?) (if (equal? new old) old (%stamped new stamp addresses time?)))])
    (fold-left
      (lambda (out component)
        (cond
          [(eq? component master)
           (ical-replace-component out component (stamped new-master component (or rewritten? stretched rule)))]
          [(not (ical-find-property component "RECURRENCE-ID")) out]
          [else
           (let* ([acted? (and (not (%ranged? component))
                               (= (%wall-of from component "RECURRENCE-ID") (%id-wall from instance)))]
                  [follows? (%follows-length? from component master)]
                  [c (%following component master (%fields master change))]
                  [c (cond
                       [(not rewritten?) (if (and stretched follows?) (%lasting from c stretched) c)]
                       [(%own-kind? move c) (%shift-own-kind move c)]
                       [else (%shift-component move calendar c master (and stretched follows? stretched))])]
                  ;; The instance acted on takes what was typed, whatever it
                  ;; had changed alone.
                  [retime? (and acted? (change-start change) (or own-kind? (and length (not (= length old-length)))))]
                  [c (cond
                       [(not acted?) c]
                       [retime? (%retimed calendar (%fields c change) (change-start change) (change-end change) (change-zone change))]
                       [else (%fields c change)])])
             (ical-replace-component out component (stamped c component (or rewritten? retime?))))]))
      calendar (%events calendar))))

(define (%recur-of form repeat)
  (let* ([until (calendar/words:repeat-until repeat)]
         [value (and until
                     (case (%form-kind form)
                       [(date) until]
                       [(floating) (%wall->date-time (+ (%date->wall until) (- %day 1)))]
                       [else (make-instant (%instant-of form (+ (%date->wall until) (- %day 1))) 0)]))])
    (make-ical-recur
      (append
        (list (cons 'frequency (calendar/words:repeat-frequency repeat))
              (cons 'interval (calendar/words:repeat-interval repeat))
              (cons 'by-day (calendar/words:repeat-days repeat))
              (cons 'by-month-day (calendar/words:repeat-month-days repeat)))
        (if value (list (cons 'until value)) '())
        (if (calendar/words:repeat-count repeat) (list (cons 'count (calendar/words:repeat-count repeat))) '())))))

;; The start moves on to the first day the rule names, which DTSTART must be.
(define (%with-rule original calendar repeat)
  (let* ([master (%master (list calendar))]
         [form (%form-of calendar master)]
         [start (%wall-of form master "DTSTART")]
         [date (%wall->date start)]
         [first (calendar/words:first-on-rule repeat date)]
         [days (- (day-number first) (day-number date))]
         [moved
          (if (= days 0)
              master
              (let ([shift (lambda (wall) (+ wall (* days %day)))])
                (%shift-component (%make-move form form days (* days %day) shift) calendar master master #f)))]
         [rule (%recur-of form repeat)])
    (when (and (calendar/words:repeat-until repeat) (plain-date<? (calendar/words:repeat-until repeat) first))
      (%refused "It would end before it starts"))
    (%covered original
      (ical-replace-component calendar master
        ;; Dates added to the old rule are not dates of the new one.
        (ical-add-property (ical-remove-properties (ical-remove-properties moved "RRULE") "RDATE")
          (make-ical-property "RRULE" rule))))))

;; Never again: what remains is the instance that was being changed.
(define (%once calendar instance change stamp addresses)
  (let*-values ([(with override) (%with-override calendar instance)])
    (let* ([plain (ical-remove-properties override "RECURRENCE-ID")]
           [others (remp (lambda (c) (string=? "VEVENT" (ical-component-name c))) (ical-component-components with))]
           [alone (make-ical-component "VCALENDAR" (ical-component-properties with) (append others (list plain)))])
      (%single alone
        (make-change (change-title change) (change-place change) (change-notes change) (change-start change)
          (change-end change) (change-zone change) #f)
        stamp addresses))))

(define (edit calendars instance scope change stamp addresses)
  "Returns CALENDARS with CHANGE made to the instance INSTANCE alone, for the SCOPE one, or to the whole event, for all, or for an event that does not repeat. STAMP is the instant of the change and ADDRESSES are yours."
  (unless (and (change? change) (memq scope '(one all)))
    (assertion-violation 'calendar/event:edit "not a change and a scope, one or all" change scope))
  (let ([calendar (car calendars)] [rest (cdr calendars)])
    (cons
      (cond
        [(not (series? calendars))
         (%single calendar change stamp addresses)]
        [(eq? scope 'one)
         (when (change-rule change) (assertion-violation 'calendar/event:edit "one instance has no rule" change))
         (let*-values ([(with override) (%with-override calendar instance)])
           (let* ([new (%fields override change)]
                  [new (if (change-start change)
                           (%retimed with new (change-start change) (change-end change) (change-zone change))
                           (if (change-zone change) (%rezoned with new (change-zone change)) new))]
                  [new (%stamped new stamp addresses (or (change-start change) (change-zone change)))])
             (%covered calendar (ical-replace-component with override new))))]
        [(eq? (change-rule change) 'never) (%once calendar instance change stamp addresses)]
        [else
         (let ([moved (%all-of calendar instance change stamp addresses)])
           (if (change-rule change)
               (%with-rule calendar moved (change-rule change))
               (%covered calendar moved)))])
      rest)))

(define (delete-instance calendars instance stamp addresses)
  "Returns CALENDARS, whose event repeats, without its instance INSTANCE, or #f when no instance is left."
  (let* ([calendar (car calendars)] [master (%master calendars)] [form (%form-of calendar master)]
         [wall (%id-wall form instance)]
         [calendar (%pinned calendar master wall)]
         [master (%master (list calendar))]
         [calendar (fold-left
                     (lambda (calendar c)
                       (if (= wall (%wall-of form c "RECURRENCE-ID"))
                           (ical-remove-component calendar c)
                           calendar))
                     calendar (%overrides calendar))]
         [master (%master (list calendar))]
         [excluded (ical-add-property master (%property form "EXDATE" (list (%value form wall))))]
         [calendar (ical-replace-component calendar master (%stamped excluded stamp addresses #t))])
    (and ((%walk calendar))
         (cons calendar (cdr calendars)))))

(define (split calendars instance new-uid stamp addresses)
  "Returns two series: CALENDARS before INSTANCE, or #f when INSTANCE is the first, and a new event under NEW-UID from INSTANCE on."
  (let* ([calendar (car calendars)] [master (%master calendars)] [form (%form-of calendar master)])
    (unless (%found calendar instance)
      (%refused "That instance is not there"))
    (let*-values ([(value) (ical-property-value
                             (make-ical-property "RECURRENCE-ID" (%form-params form) (%value form (%id-wall form instance))))]
                  [(before after) (ical-split-series calendar (ical-value master "UID") value new-uid)])
      (if (or (not before) (null? (ical-occurrences (list before) (make-plain-date 1 1 1) (make-plain-date 9998 1 1) %utc)))
          (values #f calendars)
          (let ([stamped (lambda (c) (%changed-events c (remp (lambda (e) (member e (%events calendar))) (%events c)) stamp addresses #t))])
            (values (cons (stamped before) (cdr calendars))
              (cons (stamped after) (cdr calendars))))))))

(define (splits? calendars instance)
  "Returns whether changing INSTANCE and later ones differs from changing all: it is not the first, and the rule names it."
  (guard (c [(assertion-violation? c) #f] [(and (message-condition? c) (string=? (condition-message c) "That instance is not there")) #f])
    (let-values ([(before after) (split calendars instance "first" (current-instant) '())])
      (and before #t))))

;;; Saying what an event carries

(define (%named property)
  (let ([name (ical-property-param property "CN")])
    (clean (if (and name (not (string=? "" name))) name (%address (ical-property-value property))))))

(define (%answer-of property)
  (let ([status (ical-property-param property "PARTSTAT")])
    (cond
      [(not status) 'unanswered]
      [(string-ci=? status "ACCEPTED") 'accepted]
      [(string-ci=? status "TENTATIVE") 'tentative]
      [(string-ci=? status "DECLINED") 'declined]
      [else 'unanswered])))

(define (invitees component addresses)
  "Returns those invited to the event of COMPONENT, its organiser first: each a list of the name, the answer, accepted, tentative, declined or unanswered, or organiser, and whether it is you, your addresses being ADDRESSES."
  (let* ([attendees (filter (lambda (p) (string? (ical-property-value p))) (ical-find-properties component "ATTENDEE"))]
         [organizer (ical-find-property component "ORGANIZER")]
         [organizer (and organizer (string? (ical-property-value organizer)) organizer)]
         [mine? (lambda (p) (and (member (%address (ical-property-value p)) addresses) #t))]
         [organizer-there? (and organizer
                                (exists (lambda (p) (string=? (%address (ical-property-value p)) (%address (ical-property-value organizer))))
                                  attendees))])
    (if (null? attendees)
        '()
        (append
          (if (and organizer (not organizer-there?)) (list (list (%named organizer) 'organiser (mine? organizer))) '())
          (map (lambda (p)
                 (list (%named p)
                   (if (and organizer (string=? (%address (ical-property-value p)) (%address (ical-property-value organizer))))
                       'organiser
                       (%answer-of p))
                   (mine? p)))
            attendees)))))

;; A trigger before the start, in minutes, or #f for one of a moment or after.
(define (%before-start alarm)
  (let ([trigger (ical-find-property alarm "TRIGGER")])
    (and trigger
         (let ([value (ical-property-value trigger)] [related (ical-property-param trigger "RELATED")])
           (and (span? value) (not (and related (string-ci=? related "END")))
                (let ([minutes (+ (* 1440 (+ (* 7 (span-weeks value)) (span-days value))) (* 60 (span-hours value)) (span-minutes value))])
                  (and (<= (span-sign value) 0) (- minutes))))))))

(define (reminders component)
  "Returns the minutes before its start that each reminder of COMPONENT comes, #f for one at a time it names otherwise."
  (map (lambda (alarm) (let ([m (%before-start alarm)]) (and m (abs m))))
    (ical-find-components component "VALARM")))

;;; Saying what repeats

(define (%rule-date rule form)
  (let ([until (ical-recur-until rule)])
    (and until
         (cond
           [(plain-date? until) until]
           [(instant? until) (%wall->date (%wall-at form (instant-seconds until)))]
           [else (%wall->date (%date-time->wall until))]))))

;; BYSETPOS with every weekday is Outlook's way of saying the nth of them.
(define (%position-days rule)
  (let ([positions (ical-recur-by-set-position rule)] [days (ical-recur-by-day rule)])
    (cond
      [(null? positions) days]
      [(and (= (length positions) 1) (= (length days) 1) (= 0 (car (car days))))
       (list (cons (car positions) (cdr (car days))))]
      [else #f])))

(define (repeat calendars)
  "Returns what CALENDARS repeat as: a repeat of calendar/words, never, or #f for a rule Tuna cannot say."
  (let ([master (and (pair? calendars) (%master calendars))])
    (cond
      [(not (series? calendars)) 'never]
      [else
       (let* ([calendar (car calendars)] [form (%form-of calendar master)]
              [rules (ical-find-properties master "RRULE")])
         (and (= (length rules) 1) (null? (ical-find-properties master "RDATE"))
              (let* ([rule (ical-property-value (car rules))]
                     [start (%wall->date (%wall-of form master "DTSTART"))]
                     [frequency (ical-recur-frequency rule)]
                     [days (%position-days rule)]
                     [month-days (ical-recur-by-month-day rule)])
                (and (ical-recur? rule) days
                     (not (%clocked? rule)) (null? (ical-recur-other rule))
                     (null? (ical-recur-by-year-day rule)) (null? (ical-recur-by-week-number rule))
                     (let ([make (lambda (frequency days month-days)
                                   (calendar/words:make-repeat frequency (ical-recur-interval rule) days month-days
                                     (%rule-date rule form) (ical-recur-count rule)))])
                       (case frequency
                         [(daily)
                          (and (null? (ical-recur-by-month rule)) (null? month-days) (%plain-weekdays? days)
                               (cond
                                 [(null? days) (make 'daily '() '())]
                                 [(= 1 (ical-recur-interval rule)) (make 'weekly days '())]
                                 [else #f]))]
                         [(weekly)
                          (and (null? (ical-recur-by-month rule)) (null? month-days) (%plain-weekdays? days)
                               (make 'weekly days '()))]
                         [(monthly)
                          (and (null? (ical-recur-by-month rule))
                               (cond
                                 [(and (null? days) (null? month-days)) (make 'monthly '() '())]
                                 [(and (null? days) (for-all (lambda (d) (or (> d 0) (= d -1))) month-days))
                                  (make 'monthly '() month-days)]
                                 [(and (= (length days) 1) (null? month-days) (memv (car (car days)) '(1 2 3 4 5 -1)))
                                  (make 'monthly days '())]
                                 [else #f]))]
                         [(yearly)
                          (and (null? days)
                               (or (null? (ical-recur-by-month rule))
                                   (equal? (ical-recur-by-month rule) (list (plain-date-month start))))
                               (or (null? month-days) (equal? month-days (list (plain-date-day start))))
                               (make 'yearly '() '()))]
                         [else #f]))))))])))

(define (first-id calendars)
  "Returns the name of the first instance of the series of CALENDARS, or \"\" for an event that does not repeat."
  (if (not (series? calendars))
      ""
      (let ([o ((%walk (car calendars)))])
        (if o (%instance-text (ical-occurrence-recurrence-id o)) ""))))

(define (changed-alone? calendars component)
  "Returns whether COMPONENT, of the series of CALENDARS, is an instance changed alone."
  (and (series? calendars) (ical-find-property component "RECURRENCE-ID") (not (%ranged? component))))

(define (upcoming calendars instance n zone)
  "Returns the dates, in ZONE, of the N instances of the series from INSTANCE on."
  (let* ([calendar (car calendars)] [master (%master calendars)] [form (%form-of calendar master)]
         [wall (%id-wall form instance)]
         [next (%walk calendar)])
    (let loop ([out '()] [left n])
      (let ([o (and (> left 0) (next))])
        (cond
          [(not o) (reverse out)]
          [(and (ical-occurrence-recurrence-id o) (>= (%time-wall form (ical-occurrence-recurrence-id o)) wall))
           (let ([start (%shown (ical-occurrence-start o) zone)])
             (loop (cons (if (plain-date? start) start (zoned-date-time->plain-date start)) out) (- left 1)))]
          [else (loop out left)])))))
