#!tuna
(plugin (calendar screen))
(import (calendar store) (calendar text) (calendar grid) (calendar secrets) (buffers) (document) (views) (modes) (layout) (header-line) (ui)
        (web) (haml) (tables) (hooks) (options) (timers) (saved) (ask)
        (only (datetime) current-instant instant->zoned-date-time instant-seconds zoned-date-time->plain-date
              zoned-date-time-hour zoned-date-time-minute zoned-date-time-second zoned-date-time-instant time-zone-name
              plain-date=? plain-date<? plain-date<=? plain-date-add plain-date-until plain-date->iso8601
              iso8601->plain-date span span-days))

(define %self (current-owner))

(define %name "*calendar*")

(tables:define-table keymap "Keys in a calendar.")
(tables:define-table bar-keymap "Clicks on the calendar's bar, whose part names the button.")
(hooks:define-hook mode-hook "Called in a calendar as its mode is set.")
(hooks:define-hook redrawn "Called after a calendar is drawn again, with the days it shows as they then are.")

(modes:define-major-mode mode (parent modes:special) (lighter "Calendar") (keymap keymap) (hook mode-hook) (plugin-only #t))

(saved:define-saved kept-view 'week (lambda (v) (and (memq v '(day week)) #t)))

(define %date #f)
(define %near #f)
(define %ghost #f)
(define %notice #f)
(define %notice-undo? #f)
(define %noticed #f)
(define %notice-timer #f)
(define %zone #f)
(define %zone-news #f)
(define %shown '())
(define %stale? #f)
(define %timer #f)

(define %narrow-days 3)
;; The stylesheet shows three days under 32rem, which holds about this many
;; columns of the code font.
(define %narrow-columns 57)

(define (view) "Returns the view last used, day or week." (kept-view))

(define (buffer) "Returns the buffer *calendar*, or #f." (buffers:find %name))

(define (%days n) (span [days n]))
(define (%add date n) (plain-date-add date (%days n)))
(define (%between from to) (span-days (plain-date-until from to)))
(define (%iso date) (plain-date->iso8601 date))

(define (%now) (instant->zoned-date-time (current-instant) (calendar/store:shown-zone)))

(define (today) "Returns today in the zone shown." (zoned-date-time->plain-date (%now)))

(define (%now-minute now) (+ (* 60 (zoned-date-time-hour now)) (zoned-date-time-minute now)))

(define (%dates)
  (if (eq? (view) 'day)
      (list %date)
      (let ([first (calendar/text:week-first %date)])
        ;; The stylesheet hides the days past the week but in a narrow view, so
        ;; the narrow view's first day must be one of the week's.
        (when (or (plain-date<? %near first) (> (%between first %near) 6)) (set! %near %date))
        (let ([count (max 7 (+ (%between first %near) %narrow-days))])
          (map (lambda (i) (%add first i)) (iota count))))))

(define (%atom-positions b)
  (let ([doc (buffers:document b)])
    (let loop ([p 0] [found '()])
      (if (= p (document:length doc))
          (reverse found)
          (let ([token (document:token doc p)])
            (loop (+ p 1)
              (if (and (document:node? token) (document:atom? token)) (cons (cons p token) found) found)))))))

(define (%attribute node name) (document:node-attribute node name #f))

(define (%node-at v)
  (let* ([b (views:buffer v)] [token (document:token (buffers:document b) (views:point v))])
    (and (document:node? token) (document:atom? token) token)))

(define (%date-of iso) (iso8601->plain-date iso))

(define (%ref-of node) (and (%attribute node 'id) (cons (%attribute node 'id) (%attribute node 'instance))))

;; A bar spans several days, so point on one keeps the day it was on while
;; the bar covers it.
(define (%node-date node)
  (let ([day (and node (%attribute node 'day))])
    (cond
      [(not day) %date]
      [(%attribute node 'last)
       => (lambda (last)
            (if (and (plain-date<=? (%date-of day) %date) (plain-date<=? %date (%date-of last))) %date (%date-of day)))]
      [else (%date-of day)])))

(define (date v)
  "Returns the date at point in the view V of the calendar."
  (if (and v (eq? (views:buffer v) (buffer)))
      (%node-date (%node-at v))
      (or %date (today))))

(define (event-at v)
  "Returns, for the event point is on in V, its ref and the date at point, or #f and the date."
  (let ([node (and v (eq? (views:buffer v) (buffer)) (%node-at v))])
    (values (and node (%ref-of node)) (date v))))

(define (%position-of atoms predicate)
  (cond [(find (lambda (a) (predicate (cdr a))) atoms) => car] [else #f]))

(define (%key-position atoms key)
  (%position-of atoms (lambda (node) (equal? key (%attribute node 'key)))))

(define (%node-minute node) (or (%attribute node 'start) -1))

(define (%kind? node letter) (string=? letter (substring (%attribute node 'key) 0 1)))

(define (%covers-date? node iso)
  (let ([day (%attribute node 'day)])
    (and day
         (if (%attribute node 'last)
             (and (string<=? day iso) (string<=? iso (%attribute node 'last)))
             (string=? day iso)))))

(define (%day-stops atoms iso)
  (filter (lambda (a) (and (%covers-date? (cdr a) iso) (%attribute (cdr a) 'key))) atoms))

(define (%day-position atoms date minute)
  (let* ([stops (%day-stops atoms (%iso date))]
         [events (filter (lambda (a) (%attribute (cdr a) 'length)) stops)])
    (define (distance a)
      (let ([start (%attribute (cdr a) 'start)])
        (cond
          [(and (<= start minute) (< minute (+ start (%attribute (cdr a) 'length)))) 0]
          [else (abs (- start minute))])))
    (cond
      [(pair? events)
       (car (fold-left (lambda (best a) (if (< (distance a) (distance best)) a best)) (car events) events))]
      [(%position-of stops (lambda (node) (%kind? node "m")))]
      [(%position-of stops (lambda (node) (%kind? node "b")))]
      [(pair? stops) (car (car stops))]
      [else #f])))

(define (%set-point! v position)
  (when position (views:set-point! v position)))

(define (%now-position atoms)
  (let* ([now (%now)] [minute (%now-minute now)] [iso (%iso (zoned-date-time->plain-date now))]
         [events (filter (lambda (a) (and (%attribute (cdr a) 'length) (equal? iso (%attribute (cdr a) 'day)))) atoms)]
         [ahead (filter (lambda (a) (> (+ (%attribute (cdr a) 'start) (%attribute (cdr a) 'length)) minute)) events)])
    (cond
      [(pair? ahead)
       (car (fold-left (lambda (best a) (if (< (%attribute (cdr a) 'start) (%attribute (cdr best) 'start)) a best))
              (car ahead) ahead))]
      [(%position-of atoms (lambda (node) (equal? (string-append "m " iso " ") (%attribute node 'key))))]
      [else (%day-position atoms (zoned-date-time->plain-date now) minute)])))

(define (%ref-position atoms ref date)
  (let ([of-ref? (lambda (node) (equal? ref (%ref-of node)))])
    (or (%position-of atoms (lambda (node) (and (of-ref? node) (%covers-date? node (%iso date)))))
        (%position-of atoms of-ref?))))

;; Where point was, kept by what it was on, since a redraw moves positions.
(define (%places b)
  (map (lambda (v) (let ([node (%node-at v)]) (list v node (%node-date node)))) (views:showing b)))

(define (%restore-places! b places)
  (let ([atoms (%atom-positions b)])
    (for-each
      (lambda (place)
        (let-values ([(v node date) (apply values place)])
          (let ([position (or (and node (%key-position atoms (%attribute node 'key)))
                              (and node (%ref-of node) (%ref-position atoms (%ref-of node) date))
                              (%day-position atoms date (if node (%node-minute node) 480)))])
            ;; Setting point scrolls to it, which a redraw that leaves it
            ;; where it was, as of a ghost, must not do.
            (unless (eqv? position (views:point v))
              (%set-point! v position)))))
      places)))

(define (%check-zone!)
  (let* ([zone (calendar/store:shown-zone)] [name (time-zone-name zone)])
    (when (and %zone (not (equal? name %zone)))
      (set! %zone-news (string-append "Times are in " (if name (calendar/text:city name) "another zone") " now")))
    (set! %zone name)))

(define (zone-news) "Returns what the status line says of a change of zone, or #f." %zone-news)

(define (dismiss-news!)
  "Takes back what was said of the last change and what the status line says of a change of zone."
  (set! %zone-news #f)
  (say! #f))

(define (redraw!)
  "Draws the calendar again, point staying on what it was on."
  (let ([b (buffer)])
    (when b
      (set! %stale? #f)
      (%check-zone!)
      (let* ([dates (%dates)]
             [occurrences (calendar/store:events (car dates) (%add (car (reverse dates)) 1))]
             [now (%now)]
             [near (if (eq? (view) 'day) 0 (%between (car dates) %near))]
             [datum (calendar/grid:week dates (zoned-date-time->plain-date now) (%now-minute now)
                      (instant-seconds (zoned-date-time-instant now)) near (if (eq? (view) 'day) 1 %narrow-days)
                      occurrences %ghost)]
             [places (%places b)])
        (set! %shown occurrences)
        (%keep-notice! (cons (view) (car dates)))
        (buffers:with-read-only-inhibited b
          (buffers:reconcile! b (document:token (buffers:document b) 0) (list datum)))
        (%restore-places! b places)
        (redrawn)))))

(define (shown-dates)
  "Returns the first and last dates the calendar shows, the day or the week of its date, or two #f before it has been shown."
  (cond
    [(not %date) (values #f #f)]
    [(eq? (view) 'day) (values %date %date)]
    [else (let ([first (calendar/text:week-first %date)]) (values first (%add first 6)))]))

(define (%later!) (set! %stale? #t))

;; Point's day may be moved by a click or a search, without a command of the
;; calendar.
(define (%follow-point!)
  (let ([v (layout:selected-view)] [b (buffer)])
    (when (and v b (eq? (views:buffer v) b))
      (let ([at (date v)])
        (unless (plain-date=? at %date)
          (set! %date at)
          (unless (%near? at) (set! %near at) (%later!)))))))

(define (%near? at) (< -1 (%between %near at) %narrow-days))

(define (%show-date! at)
  (set! %date at)
  (unless (%near? at) (set! %near at))
  (redraw!))

(define (%drawn? at)
  (let ([dates (%dates)])
    (and (plain-date<=? (car dates) at) (plain-date<=? at (car (reverse dates))))))

(define (%go! v at minute)
  (%show-date! at)
  (when v
    (%set-point! v (%day-position (%atom-positions (buffer)) at minute))))

(define (go! v at)
  "Shows the date AT in the view V, point on the event going on today, else on AT's first."
  ;; A jump starts the narrow view's days at its date.
  (set! %near at)
  (cond
    [(plain-date=? at (today))
     (%show-date! at)
     (%set-point! v (%now-position (%atom-positions (buffer))))]
    [else (%go! v at -1)]))

(define (shows? at narrow)
  "Returns whether the grid draws the date AT, NARROW saying the page shows three days."
  (and %date
       (cond
         [(eq? (view) 'day) (plain-date=? at %date)]
         [narrow (%near? at)]
         [else (< -1 (%between (calendar/text:week-first %date) at) 7)])))

(define (go-to! v at minute)
  "Shows the date AT in the view V, point on its event nearest MINUTE."
  (%go! v at minute))

(define (narrow? v client)
  "Returns whether CLIENT's page draws the view V as a narrow one, three days wide."
  (and client
       (let-values ([(columns rows) (views:body-size v client)])
         (and columns (< columns %narrow-columns)))))

(define (step-period! v n narrow)
  "Turns V back N periods, or forward for a positive N; NARROW says the pressing page shows three days."
  (let ([step (cond [(eq? (view) 'day) n] [narrow (* %narrow-days n)] [else (* 7 n)])]
        [minute (let ([node (%node-at v)]) (if node (%node-minute node) 480))]
        [at (date v)])
    (cond
      [(and narrow (eq? (view) 'week))
       (set! %near (%add %near step))
       (set! %date %near)
       (redraw!)]
      [else
       (set! %near (%add at step))
       (%show-date! (%add at step))])
    (%set-point! v (%day-position (%atom-positions (buffer)) %date minute))))

;; The time step-day! aims at, kept while point stays where it left it, so a
;; day without events does not lose it, as a goal column does.
(define %goal #f)

(define (step-day! v n)
  "Moves point in V to the same time N days on."
  (let* ([node (%node-at v)]
         [minute (cond
                   [(and %goal (eqv? (views:point v) (car %goal))) (cdr %goal)]
                   [node (%node-minute node)]
                   [else 480])])
    (%go! v (%add (date v) n) minute)
    (set! %goal (cons (views:point v) minute))))

(define (step-in-day! v n)
  "Moves point in V to the event N on in the same day."
  (let* ([atoms (%atom-positions (buffer))]
         [at (date v)]
         [stops (remp (lambda (a) (%kind? (cdr a) "h")) (%day-stops atoms (%iso at)))]
         [point (views:point v)]
         [index (let loop ([rest stops] [i 0])
                  (cond [(null? rest) #f] [(= (car (car rest)) point) i] [else (loop (cdr rest) (+ i 1))]))])
    (when (pair? stops)
      (let ([next (if index (max 0 (min (- (length stops) 1) (+ index n))) 0)])
        (set! %date at)
        (%set-point! v (car (list-ref stops next)))))))

(define (%place v)
  (let* ([node (%node-at v)]
         [ref (and node (%ref-of node))]
         [at (%node-date node)]
         [o (and ref (find (lambda (o) (equal? ref (calendar/store:occurrence-ref o))) %shown))])
    (cond
      [o (values o (calendar/store:start-date o) 0)]
      [else (values #f at (if node (%node-minute node) 480))])))

(define (%after? o current at minute forward?)
  (if current
      (if forward? (calendar/store:before? current o) (calendar/store:before? o current))
      (let ([day (calendar/store:start-date o)] [timed? (not (calendar/store:occurrence-all-day? o))]
            [start (calendar/store:start-minute o)])
        (if forward?
            (or (plain-date<? at day) (and (plain-date=? at day) timed? (>= start minute)))
            (or (plain-date<? day at) (and (plain-date=? at day) (or (not timed?) (< start minute))))))))

(define %weeks-ahead 13)

(define (%neighbour v n)
  (let-values ([(current at minute) (%place v)])
    (let ([forward? (> n 0)])
      (let loop ([week 0])
        (and (< week %weeks-ahead)
             (let* ([from (if forward? (%add at (* 7 week)) (%add at (* -7 (+ week 1))))]
                    [found (filter (lambda (o) (%after? o current at minute forward?))
                             (calendar/store:events from (%add from (if forward? 7 8))))])
               (cond
                 [(null? found) (loop (+ week 1))]
                 [forward? (car found)]
                 [else (car (reverse found))])))))))

(define (step-event! v n)
  "Moves point in V to the next event in time, or for a negative N the one before, and returns #f when there is none in three months."
  (let ([o (%neighbour v n)])
    (when o
      (let ([start (calendar/store:start-date o)] [ref (calendar/store:occurrence-ref o)])
        (unless (%drawn? start) (%show-date! start))
        (set! %date start)
        (unless (%near? start) (set! %near start) (redraw!))
        (%set-point! v (%ref-position (%atom-positions (buffer)) ref start))))
    (and o #t)))

(define (point-on! v ref at)
  "Shows the date AT in V, point on the event of REF, or on AT's first when REF is gone."
  (%show-date! at)
  (let ([atoms (%atom-positions (buffer))])
    (%set-point! v (or (%ref-position atoms ref at) (%day-position atoms at -1)))))

(define (point-at! v ref at title)
  "Shows the date AT in V, point on the event of the number of REF and of TITLE there, which a change may have given another instance."
  (%show-date! at)
  (let* ([found (find (lambda (o) (and (= (car ref) (car (calendar/store:occurrence-ref o)))
                                      (equal? at (calendar/store:start-date o))
                                      (string=? title (calendar/store:occurrence-title o))))
                  %shown)]
         [ref (if found (calendar/store:occurrence-ref found) ref)])
    (let ([atoms (%atom-positions (buffer))])
      (%set-point! v (or (%ref-position atoms ref at) (%day-position atoms at -1))))))

(define (set-view! v kind)
  "Shows the calendar in the view V as KIND, day or week, the date at point staying."
  (unless (memq kind '(day week)) (assertion-violation 'calendar/screen:set-view! "not day or week" kind))
  (let ([at (date v)])
    (say! #f)
    (saved:set! kept-view kind)
    (set! %near at)
    (%show-date! at)))

(define (set-ghost! ghost)
  "Draws where an event would land, a ghost of calendar/grid, or nothing for #f."
  (set! %ghost ghost)
  (redraw!))

;; Material's snackbar stays 4 to 10 seconds; the longest, since its button
;; is the way back by pointer.
(define %notice-seconds 10)

(define (%say! text undo?)
  (when %notice-timer
    (timers:cancel! %notice-timer)
    (set! %notice-timer #f))
  (set! %notice text)
  (set! %notice-undo? undo?)
  (set! %noticed #f)
  (when text
    (set! %notice-timer
      (call-as-owner %self
        (lambda ()
          (timers:run-after %notice-seconds (lambda () (set! %notice-timer #f) (say! #f) (redraw!))))))))

(define (say! text)
  "Says TEXT over the foot of the grid, with an Undo button, for a while, or nothing for #f."
  (%say! text #t))

(define (%tell! text undo?)
  (let ([b (buffer)])
    (cond
      [(and b (pair? (views:showing b))) (%say! text undo?)]
      [else (say! #f) (ask:message text)])))

(define (tell! text)
  "Says TEXT once, of a change undo takes back: over the foot of the grid where a view shows it, else in the echo area."
  (%tell! text #t))

(define (tell-final! text)
  "Says TEXT once, as tell! does, of a change undo does not take back, so with no button for it."
  (%tell! text #f))

(define (%keep-notice! drawn)
  (cond
    [(not %notice) (void)]
    [(not %noticed) (set! %noticed drawn)]
    [(not (equal? %noticed drawn)) (say! #f)]))

(define (%tick)
  (cond
    [(not (buffer)) (timers:cancel! %timer) (set! %timer #f)]
    [else
     (calendar/store:refresh!)
     (if (and (buffer) (pair? (views:showing (buffer)))) (redraw!) (%later!))]))

(define (%start-clock!)
  (unless %timer
    (set! %timer
      (call-as-owner %self
        (lambda () (timers:run-after (- 60 (zoned-date-time-second (%now))) %tick 60))))))

(define (%buffer!)
  (or (buffer)
      (let ([b (buffers:make %name (calendar/grid:empty))])
        (buffers:set-silent! b #t)
        (modes:set-major-mode mode b)
        (buffers:set-read-only! b #t)
        b)))

(define (show!)
  "Shows the calendar at today, in the selected view, point on the event going on or the next one."
  (calendar/store:open!)
  (let ([b (%buffer!)] [at (today)])
    (set! %date at)
    (set! %near at)
    (%start-clock!)
    (let ([shown (layout:reuse-view b)])
      (if shown (layout:select! shown) (layout:switch-to-buffer b)))
    (redraw!)
    (let ([v (layout:selected-view)])
      (when (eq? (views:buffer v) b)
        (%set-point! v (%now-position (%atom-positions b)))))))

(define (%titles)
  (if (eq? (view) 'day)
      (let ([long (calendar/text:day-with-year %date)] [short (calendar/text:short-day %date)])
        (values long short short))
      (let ([first (calendar/text:week-first %date)])
        (values (calendar/text:week-title first)
          (calendar/text:days-title first (%add first 6))
          (calendar/text:days-title %near (%add %near (- %narrow-days 1)))))))

(define (%button part label pressed content)
  (haml (:button.ui-button ([type "button"] [tabindex "-1"] [aria-label label] [aria-pressed (and pressed "true")]
                            [data-tuna-at (views:keymap-mark bar-keymap part)])
          content)))

(define (%here? v) (and %date (eq? (views:buffer v) (buffer))))

(define (%draw-toolbar v)
  (and (%here? v)
       (let-values ([(long short three) (%titles)])
         (haml (:div.calendar-toolbar
                 (:div.calendar-toolbar-nav
                   (%button "previous" "Previous" #f "‹") (%button "today" "Today" #f "Today") (%button "next" "Next" #f "›"))
                 (:h1.calendar-toolbar-title (:span.calendar-long long) (:span.calendar-short short) (:span.calendar-three three))
                 (:div.calendar-toolbar-views ([role "group"] [aria-label "View"])
                   (%button "day" "Day" (eq? (view) 'day) "Day") (%button "week" "Week" (eq? (view) 'week) "Week"))
                 (:div.calendar-toolbar-new
                   ;; The panel, which also adds one, is not in every sidebar.
                   (when (and (calendar/store:ready?) (null? (calendar/store:synced-accounts)))
                     (%button "accounts" "Add account" #f "Add account"))
                   (%button "new" "New event" #f (list "+" (haml (:span.calendar-word " New"))))))))))

;; The status is drawn before it has words, so a screen reader hears them
;; come.
(define (%draw-notice v client)
  (and (%here? v)
       (haml (:div.calendar-said ([role "status"])
               (when %notice
                 (haml (:div.calendar-notice
                         (:span.calendar-notice-said %notice)
                         (when %notice-undo? (%button "undo" "Undo" #f "Undo  C-/")))))))))

(ui:define-segment toolbar (show %draw-toolbar))

(define (%mode-settings)
  (options:set-local! views:holds-all? #f views:position-description #f))

(define (%option-changed option value)
  (when (memq option (list calendar/text:clock calendar/text:week-start calendar/store:zone))
    (%later!)))

;; A raise here would skip the advice inside, which draws every page.
(define (%batch-ended ended)
  (guard (c [(not (or (cancelled? c) (warning-only? c))) (report (calendar/secrets:reportable c))])
    (when (buffer)
      (%follow-point!)
      (when (and %stale? (pair? (views:showing (buffer)))) (redraw!))))
  (ended))

(tables:set! header-line:segments toolbar (header-line:staying 10 0))
(tables:set! views:floats %draw-notice (views:edge end))
(tables:set! web:stylesheets 'calendar "screen.css")
(hooks:add! mode-hook %mode-settings)
(hooks:add! calendar/store:changed %later!)
(hooks:add! options:changed %option-changed)
(advice-add! batch-ended %batch-ended)
