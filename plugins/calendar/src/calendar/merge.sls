#!tuna
(plugin (calendar merge))
(import (ical) (calendar event)
        (only (datetime) instant? instant<? instant->iso8601 plain-date? plain-date->iso8601 plain-date-time?
              plain-date-time->iso8601 zoned-date-time? zoned-date-time-instant))

;; A server restamps these on any change, or keeps counts of its own.
(define %restamped '("DTSTAMP" "CREATED" "PRODID" "LAST-MODIFIED" "SEQUENCE"))

(define %when-names '("DTSTART" "DTEND" "DURATION" "DUE" "RRULE"))

(define %set-names '("EXDATE" "RDATE"))

(define (%instance-component? c)
  (member (ical-component-name c) '("VEVENT" "VTODO" "VJOURNAL")))

(define (%label field)
  (cond
    [(string=? field "when") "When"]
    [(string=? field "SUMMARY") "Title"]
    [(string=? field "LOCATION") "Where"]
    [(string=? field "DESCRIPTION") "Notes"]
    [(string=? field "ATTENDEE") "Guests"]
    [(string=? field "ORGANIZER") "Organiser"]
    [(string=? field "VALARM") "Alarms"]
    [(string=? field "EXDATE") "Skipped dates"]
    [(string=? field "RDATE") "Added dates"]
    [else field]))

(define (%count x list) (fold-left (lambda (n y) (if (equal? x y) (+ n 1) n)) 0 list))

(define (%same-items? a b)
  (and (= (length a) (length b))
       (for-all (lambda (x) (= (%count x a) (%count x b))) a)))

(define (%address value)
  (if (string? value) (string-downcase value) value))

;; A server may write parameters and the lines of one name in another order.
(define (%canonical property)
  (cons (list-sort (lambda (a b) (string<? (car a) (car b))) (ical-property-params property))
    (if (member (ical-property-name property) '("ATTENDEE" "ORGANIZER"))
        (%address (ical-property-value property))
        (ical-property-value property))))

(define (%sorted items)
  (list-sort (lambda (a b) (string<? (format "~s" a) (format "~s" b))) items))

(define (%canonical-component c)
  (list (ical-component-name c)
    (%sorted
      (map (lambda (p) (cons (ical-property-name p) (%canonical p)))
        (remp (lambda (p) (member (ical-property-name p) %restamped)) (ical-component-properties c))))
    (%sorted (map %canonical-component (ical-component-components c)))))

;; The time a RECURRENCE-ID or one value of a list of dates names, however
;; it is written.
(define (%time-key calendar property value)
  (let ([time (ical-property-time (make-ical-property "DTSTART" (ical-property-params property) value) calendar)])
    (cond
      [(plain-date? time) (plain-date->iso8601 time)]
      [(plain-date-time? time) (plain-date-time->iso8601 time)]
      [(zoned-date-time? time) (instant->iso8601 (zoned-date-time-instant time))]
      [else (instant->iso8601 time)])))

(define (%instance calendar component)
  (let ([id (ical-find-property component "RECURRENCE-ID")])
    (if id (%time-key calendar id (ical-property-value id)) "")))

(define (%set-values calendar component name)
  (apply append
    (map (lambda (p)
           (let ([value (ical-property-value p)])
             (map (lambda (v)
                    (cons (guard (c [(not (warning-only? c)) v]) (%time-key calendar p v))
                      (make-ical-property name (ical-property-params p) (list v))))
               (if (list? value) value (list value)))))
      (ical-find-properties component name))))

(define (%field-names component)
  (if component
      (fold-left
        (lambda (names name) (if (member name names) names (append names (list name))))
        '()
        (append
          (map (lambda (p)
                 (let ([name (ical-property-name p)])
                   (if (member name %when-names) "when" name)))
            (remp (lambda (p) (member (ical-property-name p) %restamped)) (ical-component-properties component)))
          (map ical-component-name (ical-component-components component))))
      '()))

(define (%lines component field)
  (cond
    [(not component) '()]
    [(string=? field "when")
     (filter (lambda (p) (member (ical-property-name p) %when-names)) (ical-component-properties component))]
    [else (ical-find-properties component field)]))

(define (%value component field)
  (if (not component)
      '()
      (append
        (map (lambda (p) (cons (ical-property-name p) (%canonical p))) (%lines component field))
        (map %canonical-component (ical-find-components component field)))))

(define (%field=? a b field)
  (%same-items? (%value a field) (%value b field)))

(define (%all-fields . components)
  (fold-left
    (lambda (names component)
      (fold-left (lambda (names name) (if (member name names) names (append names (list name)))) names
        (%field-names component)))
    '() components))

(define (%component=? a b)
  (cond
    [(and (not a) (not b)) #t]
    [(or (not a) (not b)) #f]
    [else (for-all (lambda (f) (%field=? a b f)) (%all-fields a b))]))

(define-record-type (%version %make-version %version?)
  (sealed #t)
  (fields calendars entries))

(define (%read bytes)
  (if (not bytes)
      (%make-version '() '())
      (let ([calendars (calendar/event:parse bytes)])
        (%make-version calendars
          (apply append
            (map (lambda (calendar)
                   (map (lambda (c) (cons (%key-of calendar c) c))
                     (filter %instance-component? (ical-component-components calendar))))
              calendars))))))

(define (%key-of calendar component)
  (string-append (ical-component-name component) " " (%instance calendar component)))

(define (%entry version key)
  (cond [(assoc key (%version-entries version)) => cdr] [else #f]))

(define (%master version)
  (exists (lambda (e) (and (char=? #\space (string-ref (car e) (- (string-length (car e)) 1))) (cdr e)))
    (%version-entries version)))

(define (%keys . versions)
  (fold-left
    (lambda (keys version)
      (fold-left (lambda (keys entry) (if (member (car entry) keys) keys (append keys (list (car entry))))) keys
        (%version-entries version)))
    '() versions))

(define (%master-key? key) (char=? #\space (string-ref key (- (string-length key) 1))))

(define (%key-time key)
  (let loop ([i 0])
    (if (char=? (string-ref key i) #\space) (substring key (+ i 1) (string-length key)) (loop (+ i 1)))))

(define (%skips version time)
  (let ([master (%master version)])
    (and master
         (exists (lambda (v) (equal? time (car v)))
           (%set-values (car (%version-calendars version)) master "EXDATE")))))

;; Whether MINE's and THEIRS's changes to the series cannot stand together:
;; a side that moved all of it, or changed its end, against a side that
;; changed an instance or its skipped or added dates, which are named by the
;; old times.
(define (%series-clash? base mine theirs)
  (let ([b (%master base)] [m (%master mine)] [t (%master theirs)])
    (define (moved? master) (not (%field=? b master "when")))
    (define (instances-changed? version master)
      (or (not (%field=? b master "EXDATE"))
          (not (%field=? b master "RDATE"))
          (exists (lambda (key)
                    (and (not (%master-key? key))
                         (not (%component=? (%entry base key) (%entry version key)))))
            (%keys base version))))
    (and b m t
         (or (ical-find-property b "RRULE") (ical-find-property m "RRULE") (ical-find-property t "RRULE"))
         (or (and (moved? m) (instances-changed? theirs t))
             (and (moved? t) (instances-changed? mine m))))))

(define (%choose base mine theirs field)
  (cond
    [(%field=? base mine field) 'theirs]
    [(%field=? base theirs field) 'mine]
    [(%field=? mine theirs field) 'theirs]
    [(member field %set-names) 'union]
    [(string=? field "ATTENDEE") (%choose-guests base mine theirs)]
    [else 'clash]))

(define (%by-address component)
  (map (lambda (p) (cons (%address (ical-property-value p)) p))
    (if component (ical-find-properties component "ATTENDEE") '())))

(define (%guest base mine theirs address)
  (define (line entries) (cond [(assoc address entries) => cdr] [else #f]))
  (define (same? a b) (equal? (and a (%canonical a)) (and b (%canonical b))))
  (let ([b (line base)] [m (line mine)] [t (line theirs)])
    (cond
      [(same? b m) t]
      [(same? b t) m]
      [(same? m t) t]
      [else 'clash])))

(define (%addresses . lists)
  (fold-left
    (lambda (found entries)
      (fold-left (lambda (found e) (if (member (car e) found) found (append found (list (car e))))) found entries))
    '() lists))

(define (%guest-lines base mine theirs side)
  (let ([b (%by-address base)] [m (%by-address mine)] [t (%by-address theirs)])
    (filter values
      (map (lambda (address)
             (let ([line (%guest b m t address)])
               (if (eq? line 'clash)
                   (let ([chosen (assoc address (if (eq? side 'mine) m t))])
                     (and chosen (cdr chosen)))
                   line)))
        (%addresses t m b)))))

(define (%choose-guests base mine theirs)
  (let ([b (%by-address base)] [m (%by-address mine)] [t (%by-address theirs)])
    (if (exists (lambda (address) (eq? 'clash (%guest b m t address))) (%addresses t m b))
        'clash
        'union)))

(define (%union base mine theirs base-calendar mine-calendar theirs-calendar field)
  (let ([b (if base (%set-values base-calendar base field) '())]
        [m (%set-values mine-calendar mine field)]
        [t (%set-values theirs-calendar theirs field)])
    (define (in? v entries) (and (assoc (car v) entries) #t))
    (map cdr
      (append
        (remp (lambda (v) (and (in? v b) (not (in? v m)))) t)
        (filter (lambda (v) (and (not (in? v b)) (not (in? v t)))) m)))))

(define (%with-lines component field lines)
  (let ([of-field? (lambda (p)
                     (let ([name (ical-property-name p)])
                       (if (string=? field "when") (member name %when-names) (string=? name field))))])
    (make-ical-component (ical-component-name component)
      (let loop ([rest (ical-component-properties component)] [placed? #f])
        (cond
          [(null? rest) (if placed? '() lines)]
          [(of-field? (car rest))
           (if placed? (loop (cdr rest) #t) (append lines (loop (cdr rest) #t)))]
          [else (cons (car rest) (loop (cdr rest) placed?))]))
      (ical-component-components component))))

(define (%with-components component name components)
  (make-ical-component (ical-component-name component) (ical-component-properties component)
    (append (remp (lambda (c) (string=? name (ical-component-name c))) (ical-component-components component))
      components)))

(define (%later a b)
  (let ([time (lambda (p) (let ([v (and p (ical-property-value p))]) (and (instant? v) v)))])
    (cond
      [(not (time b)) a]
      [(not (time a)) b]
      [(instant<? (time a) (time b)) b]
      [else a])))

(define (%stamped merged mine)
  (let* ([restamp (lambda (out name pick)
                    (let* ([theirs (ical-find-property out name)] [ours (ical-find-property mine name)]
                           [chosen (pick theirs ours)])
                      (if chosen (ical-set-property out chosen) out)))]
         [larger (lambda (a b)
                   (let ([n (lambda (p) (let ([v (and p (ical-property-value p))]) (if (integer? v) v -1)))])
                     (if (> (n b) (n a)) b a)))])
    (restamp (restamp (restamp merged "SEQUENCE" larger) "LAST-MODIFIED" %later) "DTSTAMP" %later)))

(define (%merge-component base mine theirs calendars side clash! wholesale)
  (let-values ([(base-calendar mine-calendar theirs-calendar) (apply values calendars)])
    (let loop ([fields (%all-fields theirs mine base)] [out theirs] [used-mine? #f])
      (if (null? fields)
          (if used-mine? (%stamped out mine) out)
          (let* ([field (car fields)]
                 [choice (if (member field wholesale) 'wholesale (%choose base mine theirs field))])
            (when (eq? choice 'clash) (clash! (%label field)))
            (let ([guests? (and (string=? field "ATTENDEE") (memq choice '(union clash)))]
                  [from-mine? (or (eq? choice 'mine)
                                  (and (memq choice '(clash wholesale)) (eq? side 'mine)))])
              (cond
                [guests?
                 (loop (cdr fields) (%with-lines out field (%guest-lines base mine theirs side)) #t)]
                [from-mine?
                 (loop (cdr fields)
                   (if (null? (ical-find-components mine field))
                       (%with-components (%with-lines out field (%lines mine field)) field '())
                       (%with-components out field
                         (%components-with-server-lines (if base (ical-find-components base field) '())
                           (ical-find-components mine field) (ical-find-components theirs field))))
                   #t)]
                [(eq? choice 'union)
                 (loop (cdr fields)
                   (%with-lines out field (%union base mine theirs base-calendar mine-calendar theirs-calendar field))
                   #t)]
                [else (loop (cdr fields) out used-mine?)])))))))

;; Which of THERE each of CHOSEN, the alarms of an event, stands for, as pairs:
;; the one set for the same time, else, where mine set another time, the next
;; one BASE also has.
(define (%counterparts base chosen there)
  (define (same-time? a b)
    (and (string=? (ical-component-name a) (ical-component-name b)) (%field=? a b "ACTION") (%field=? a b "TRIGGER")))
  (define (pair-each pairs match?)
    (fold-left
      (lambda (pairs c)
        (let ([t (and (not (assq c pairs))
                      (find (lambda (t) (and (match? c t) (not (exists (lambda (p) (eq? t (cdr p))) pairs)))) there))])
          (if t (cons (cons c t) pairs) pairs)))
      pairs chosen))
  (pair-each (pair-each '() same-time?)
    (lambda (c t)
      (and (string=? (ical-component-name c) (ical-component-name t))
           (exists (lambda (b) (same-time? b t)) base)))))

;; CHOSEN, taken in the place of THERE, with the lines THERE alone has: a
;; server that writes a line into what it stores writes it again after every
;; write without it, so the change never counts as sent.
(define (%with-server-lines base chosen there)
  (make-ical-component (ical-component-name chosen)
    (append (ical-component-properties chosen)
      (remp (lambda (p)
              (let ([name (ical-property-name p)])
                (or (member name %when-names) (ical-find-property chosen name)
                    (and base (ical-find-property base name)))))
        (ical-component-properties there)))
    (%components-with-server-lines (if base (ical-component-components base) '())
      (ical-component-components chosen) (ical-component-components there))))

(define (%components-with-server-lines base chosen there)
  (let ([pairs (%counterparts base chosen there)])
    (define (named? c list)
      (exists (lambda (x) (string=? (ical-component-name c) (ical-component-name x))) list))
    (append
      (map (lambda (c)
             (cond
               [(assq c pairs) =>
                (lambda (p)
                  (let ([old (%counterparts '() (list (cdr p)) base)])
                    (%with-server-lines (and (pair? old) (cdar old)) c (cdr p))))]
               [else c]))
        chosen)
      (remp (lambda (c) (or (named? c chosen) (named? c base))) there))))

;; CALENDAR with ENTRIES, each a pair of a key and an event, and ZONES, each
;; in the place of the one it stands for, so that what was not changed stays
;; where the server has it. New definitions of zones stand before the events.
(define (%calendar-with calendar entries zones)
  (define (zone-of name) (find (lambda (z) (equal? name (ical-value z "TZID"))) zones))
  (define own (map (lambda (z) (ical-value z "TZID")) (ical-find-components calendar "VTIMEZONE")))
  (define new-zones (remp (lambda (z) (member (ical-value z "TZID") own)) zones))
  (make-ical-component (ical-component-name calendar) (ical-component-properties calendar)
    (let loop ([rest (ical-component-components calendar)] [entries entries] [new-zones new-zones])
      (cond
        [(null? rest) (append new-zones (map cdr entries))]
        [(%instance-component? (car rest))
         (let* ([key (%key-of calendar (car rest))] [entry (assoc key entries)])
           (append new-zones
             (if entry (list (cdr entry)) '())
             (loop (cdr rest) (if entry (remq entry entries) entries) '())))]
        [(string=? "VTIMEZONE" (ical-component-name (car rest)))
         (cons (or (zone-of (ical-value (car rest) "TZID")) (car rest)) (loop (cdr rest) entries new-zones))]
        [else (cons (car rest) (loop (cdr rest) entries new-zones))]))))

(define (%zones version)
  (apply append (map (lambda (c) (ical-find-components c "VTIMEZONE")) (%version-calendars version))))

(define (%zone-named zones name)
  (find (lambda (z) (equal? name (ical-value z "TZID"))) zones))

(define (%named-zones components)
  (fold-left
    (lambda (names component)
      (fold-left (lambda (names property)
                   (let ([zone (ical-property-param property "TZID")])
                     (if (and zone (not (member zone names))) (cons zone names) names)))
        names (ical-component-properties component)))
    '() components))

(define (%merged-zones base mine theirs entries)
  (let ([theirs-zones (%zones theirs)] [mine-zones (%zones mine)] [base-zones (%zones base)]
        [used (%named-zones entries)])
    (append
      (map (lambda (z)
             (let* ([name (ical-value z "TZID")] [ours (%zone-named mine-zones name)] [old (%zone-named base-zones name)])
               (if (and ours (member name used)
                        (not (and old (equal? (%canonical-component old) (%canonical-component ours))))
                        (and old (equal? (%canonical-component old) (%canonical-component z))))
                   ours
                   z)))
        theirs-zones)
      (filter (lambda (z)
                (let ([name (ical-value z "TZID")])
                  (and (member name used) (not (%zone-named theirs-zones name)))))
        mine-zones))))

;; A changed instance one side alone made is compared with what the series
;; has there on each side, so that what the other did to the whole series
;; reaches it too.
(define (%sides-of base mine theirs key)
  (let ([b (%entry base key)] [m (%entry mine key)] [t (%entry theirs key)])
    (define (slot-of version like) (calendar/event:slot (%version-calendars version) like))
    (if (or b (%master-key? key) (not (or m t)))
        (values b m t)
        (let* ([like (or m t)]
               [old (slot-of base like)]
               [mine-there (and old (or m (slot-of mine like)))]
               [theirs-there (and old (or t (slot-of theirs like)))])
          (if (and mine-there theirs-there)
              (values old mine-there theirs-there)
              (values b m t))))))

(define (%merge-entries base mine theirs side clash!)
  (let ([series-clash? (%series-clash? base mine theirs)])
    (when series-clash? (clash! "When"))
    (map (lambda (key)
             (let*-values ([(b m t) (%sides-of base mine theirs key)])
               (define (preferred)
                 (cond
                   [(eq? side 'theirs) t]
                   [(and m t) (%with-server-lines b m t)]
                   [else m]))
               (define (component-merged b m t)
                 (%merge-component b m t
                   (list (and (pair? (%version-calendars base)) (car (%version-calendars base)))
                     (car (%version-calendars mine)) (car (%version-calendars theirs)))
                   side clash!
                   (if (and series-clash? (%master-key? key)) '("when" "EXDATE" "RDATE") '())))
               (define (skipped-there? other changed)
                 (and (not (%master-key? key))
                      changed
                      (not (%component=? b changed))
                      (%skips other (%key-time key))
                      (not (%skips base (%key-time key)))))
               (cond
                 [(and series-clash? (%master-key? key)) (component-merged b m t)]
                 [series-clash? (preferred)]
                 [(or (skipped-there? theirs m) (skipped-there? mine t))
                  (clash! "When")
                  (preferred)]
                 [(%component=? m b) t]
                 [(%component=? t b) m]
                 [(%component=? m t) t]
                 [(and m t) (component-merged b m t)]
                 [else
                  (clash! (if (%master-key? key) "Removed" "When"))
                  (preferred)])))
      (%keys theirs mine base))))

(define (%keyed-entries base mine theirs side clash!)
  "Returns the events of the merge, each a pair of its key and the event."
  (let ([keys (%keys theirs mine base)])
    (filter cdr (map cons keys (%merge-entries base mine theirs side clash!)))))

(define (%unique names)
  (fold-left (lambda (kept name) (if (member name kept) kept (append kept (list name)))) '() names))

(define (%combine base mine theirs side)
  "Returns the merged data and the labels of the fields in conflict."
  (let ([clashes '()])
    (let* ([b (%read base)] [m (%read mine)] [t (%read theirs)]
           [keyed (%keyed-entries b m t side (lambda (label) (set! clashes (cons label clashes))))]
           [entries (map cdr keyed)]
           [calendars (%version-calendars t)])
      (values
        (cond
          ;; Unchanged text is taken as it came, so it goes back byte for byte.
          [(and (= (length entries) (length (%version-entries t)))
                (for-all (lambda (e) (memq e (map cdr (%version-entries t)))) entries))
           theirs]
          [(and base (bytevector=? base theirs)) mine]
          [else
           (calendar/event:text
             (cons (%calendar-with (car calendars) keyed (%merged-zones b m t entries)) (cdr calendars)))])
        (%unique (reverse clashes))))))

(define (%check who data)
  (unless (bytevector? data) (assertion-violation who "not iCalendar data" data)))

(define (merge base mine theirs)
  "Returns what MINE and THEIRS, two changes of the iCalendar data BASE, or #f for none, come to together, and the labels of the fields both changed to different values, in which case the data is #f."
  (when base (%check 'calendar/merge:merge base))
  (%check 'calendar/merge:merge mine)
  (%check 'calendar/merge:merge theirs)
  (cond
    [(bytevector=? mine theirs) (values theirs '())]
    [(and base (bytevector=? base mine)) (values theirs '())]
    [(and base (bytevector=? base theirs)) (values mine '())]
    [else
     (let-values ([(data clashes) (%combine base mine theirs 'mine)])
       (values (and (null? clashes) data) clashes))]))

(define (keep-mine base mine theirs)
  "Returns the merge of MINE and THEIRS over BASE, mine taken for what both changed."
  (let-values ([(data clashes) (%combine base mine theirs 'mine)])
    data))

(define (keep-theirs base mine theirs)
  "Returns the merge of MINE and THEIRS over BASE, theirs taken for what both changed."
  (let-values ([(data clashes) (%combine base mine theirs 'theirs)])
    data))

(define (%differing a b)
  (let ([x (%read a)] [y (%read b)])
    (%unique
      (apply append
        (map (lambda (key)
               (let ([p (%entry x key)] [q (%entry y key)])
                 (cond
                   [(%component=? p q) '()]
                   [(and p q)
                    (map %label (remp (lambda (f) (%field=? p q f)) (%all-fields p q)))]
                   [else (list (if (%master-key? key) "Removed" "When"))])))
          (%keys x y))))))

(define (differences a b)
  "Returns the labels of the fields in which the iCalendar data A and B differ."
  (if (bytevector=? a b) '() (%differing a b)))

(define (same? a b)
  "Returns whether no field of the iCalendar data A differs from B's."
  (null? (differences a b)))

;; Guests and skipped or added dates are each a set, so each of their values
;; is looked at by itself.
(define (%field-values component field)
  (if (string=? field "ATTENDEE")
      (map (lambda (e) (cons (car e) (%canonical (cdr e)))) (%by-address component))
      (map (lambda (p) (cons (ical-property-value p) #t)) (%lines component field))))

;; Each thing SENT changed from BASE, as (old new there), where TEXT is what a
;; server has: a field's value, or a guest or date of a field that is a set.
(define (%changes base sent text)
  (let ([b (%read base)] [s (%read sent)] [t (%read text)])
    (apply append
      (map (lambda (key)
             (let ([old (%entry b key)] [new (%entry s key)] [there (%entry t key)])
               (cond
                 [(%component=? old new) '()]
                 [(not (and new there)) (list (list (and old #t) (and new #t) (and there #t)))]
                 [else
                  (apply append
                    (map (lambda (field)
                           (cond
                             [(or (string=? field "ATTENDEE") (member field %set-names))
                              (let ([o (%field-values old field)] [n (%field-values new field)] [w (%field-values there field)])
                                (define (at key list) (cond [(assoc key list) => cdr] [else #f]))
                                (filter values
                                  (map (lambda (key)
                                         (and (not (equal? (at key o) (at key n)))
                                              ;; Each boxed, to be compared whole and not as lines.
                                              (list (vector (at key o)) (vector (at key n)) (vector (at key w)))))
                                    (%addresses o n))))]
                             [(%field=? old new field) '()]
                             [else (list (list (%value old field) (%value new field) (%value there field)))]))
                      (%all-fields old new)))])))
        (%keys b s)))))

(define (%same-value? a b)
  (if (and (pair? a) (pair? b)) (%same-items? a b) (equal? a b)))

(define (keeps-changes? base sent text)
  "Returns whether all that SENT changed from BASE, or all of SENT for #f, has SENT's value in TEXT, whatever else TEXT changed."
  (for-all (lambda (change) (%same-value? (cadr change) (caddr change))) (%changes base sent text)))

(define (keeps-none? base sent text)
  "Returns whether TEXT has SENT's value of nothing SENT changed of BASE, and BASE's value of some of it."
  (let ([changes (%changes base sent text)])
    (and (not (exists (lambda (change) (%same-value? (cadr change) (caddr change))) changes))
         (exists (lambda (change) (%same-value? (car change) (caddr change))) changes))))

(define (kept-apart base mine theirs)
  "Returns, for two changes of BASE that conflict, the labels of the fields in conflict, those only MINE changed and those only THEIRS changed."
  (let-values ([(data clashes) (%combine base mine theirs 'mine)])
    (let ([changed (lambda (version)
                     (remp (lambda (label) (member label clashes)) (if base (%differing base version) '())))])
      (values clashes (changed mine) (changed theirs)))))
