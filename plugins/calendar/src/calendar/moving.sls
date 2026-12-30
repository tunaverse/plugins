#!tuna
(plugin (calendar moving))
(import (calendar screen) (calendar store) (calendar grid) (calendar form) (calendar text) (calendar event) (calendar confirm) (calendar page)
        (keys) (views) (layout) (web) (ask) (tables)
        (only (datetime) instant->zoned-date-time instant-add instant-seconds zoned-date-time-instant
              zoned-date-time-time-zone zoned-date-time->plain-date zoned-date-time-hour zoned-date-time-minute
              make-plain-date plain-date-add span time-zone-name))

(tables:define-table drag-keymap "Motion and release while the button that pressed on the grid is held.")
(tables:define-table nudge-keymap "Keys while an event is being moved by key.")

(define-record-type (%span %make-span %span?)
  (sealed #t)
  (fields (immutable days? %span-days?) (immutable from %span-from) (immutable to %span-to)))

(define-record-type (%held %make-held %held?)
  (sealed #t)
  (fields (immutable ref %held-ref) (immutable data %held-data) (immutable occurrence %held-occurrence)
          (immutable span %held-span) (immutable zone %held-zone)))

(define-record-type (%gesture %make-gesture %gesture?)
  (sealed #t)
  (fields (immutable client %gesture-client) (immutable view %gesture-view) (immutable mode %gesture-mode)
          (immutable days? %gesture-days?) (immutable at %gesture-at) (immutable ref %gesture-ref)
          (immutable held %gesture-held) (mutable now %gesture-now %gesture-now-set!)
          (mutable refused? %gesture-refused? %gesture-refused?-set!) (mutable end %gesture-end %gesture-end-set!)))

(define %drag #f)
(define %nudge #f)

(define %quarter 15)

(define (%days n) (span [days n]))
(define %epoch (make-plain-date 1970 1 1))
(define (%date day) (plain-date-add %epoch (%days day)))
(define (%day date) (calendar/event:day-number date))

(define (%floor m) (* %quarter (exact (floor (/ m %quarter)))))
(define (%round m) (%floor (+ m (/ %quarter 2))))

(define (%seconds time) (instant-seconds (zoned-date-time-instant time)))

(define (%wall time) (+ (* 1440 (%day (zoned-date-time->plain-date time))) (%minute time)))

(define (%minute time) (+ (* 60 (zoned-date-time-hour time)) (zoned-date-time-minute time)))

(define (%moment wall)
  (let-values ([(at skipped?) (calendar/store:moment %epoch wall)])
    at))

;; A step onto a time the clocks skip goes on the same way, since moving the
;; time on, as a typed one is, could carry it back the way it came.
(define (%past-gap wall step)
  (let-values ([(at skipped?) (calendar/store:moment %epoch wall)])
    (if skipped? (%past-gap (+ wall step) step) wall)))

(define (%plus moment seconds)
  (instant->zoned-date-time (instant-add (zoned-date-time-instant moment) (span [seconds seconds]))
    (zoned-date-time-time-zone moment)))

(define (%length o)
  (- (%seconds (calendar/store:occurrence-end o)) (%seconds (calendar/store:occurrence-start o))))

;; An event of a day or more is a bar, moved by days.
(define (%occurrence-span o)
  (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)])
    (cond
      [(calendar/store:occurrence-all-day? o) (%make-span #t (%day start) (%day end))]
      [(>= (%length o) 86400)
       (let ([last (%day (zoned-date-time->plain-date end))])
         (%make-span #t (%day (calendar/store:start-date o)) (if (= 0 (%minute end)) last (+ 1 last))))]
      [else
       (let ([from (%wall start)])
         (%make-span #f from (+ from (div (%length o) 60))))])))

(define (%span=? a b) (and (= (%span-from a) (%span-from b)) (= (%span-to a) (%span-to b))))

(define (%spot posn v)
  (calendar/grid:spot-at-posn posn (calendar/screen:narrow? v (web:current-client))))

(define (%spot-date days? at) (%date (if days? at (div (floor at) 1440))))

(define (%hold ref date)
  (let* ([o (calendar/store:find-occurrence ref date)] [data (calendar/store:data (car ref))])
    (and o data (%make-held ref data o (%occurrence-span o) (time-zone-name (calendar/store:shown-zone))))))

;; A span is in the clock of the zone it was taken in, so one kept across a
;; change of zone names other times.
(define (%zone-changed? held)
  (not (equal? (%held-zone held) (time-zone-name (calendar/store:shown-zone)))))

(define (%say-zone-changed!)
  (ask:message "The time zone changed; nothing was moved"))

(define (%may-change? held)
  (let* ([o (%held-occurrence held)] [calendar (calendar/store:occurrence-calendar o)])
    (cond
      [(not (calendar/store:calendar-writable? calendar))
       (ask:message (calendar/store:read-only-text calendar))
       #f]
      [else #t])))

(define (%title held) (calendar/store:occurrence-title (%held-occurrence held)))

(define (%color held)
  (calendar/store:calendar-color (calendar/store:occurrence-calendar (%held-occurrence held))))

(define (%ghost held days? from to)
  (let ([title (if held (%title held) "New event")]
        [color (if held (%color held) (calendar/store:calendar-color (calendar/store:default-calendar)))]
        [origin (and held (%held-ref held))])
    (if days?
        (calendar/grid:make-ghost (%date from) #f (- to from) title color origin)
        (let ([start (mod from 1440)])
          (calendar/grid:make-ghost (%date (div from 1440)) start (+ start (- to from)) title color origin)))))

(define (%draw! held s)
  (calendar/screen:set-ghost! (%ghost held (%span-days? s) (%span-from s) (%span-to s))))

(define (%dragged drag at)
  (let* ([held (%gesture-held drag)] [s (and held (%held-span held))]
         [days? (%gesture-days? drag)] [pressed (%gesture-at drag)])
    ;; A hand drifts into the next column as it drags down, so what stays
    ;; within a day takes only the time of day from where the pointer is.
    (define (on-day minute) (+ (* 1440 (div (floor minute) 1440)) (mod at 1440)))
    (case (%gesture-mode drag)
      [(make)
       (if days?
           (%make-span #t (min pressed at) (+ 1 (max pressed at)))
           (let ([at (on-day pressed)])
             (if (< at pressed)
                 (%make-span #f (%floor at) (+ %quarter (%floor pressed)))
                 (let ([from (%floor pressed)])
                   (%make-span #f from (max (+ from %quarter) (%round at)))))))]
      [(move)
       (let* ([delta (- at pressed)]
              ;; The distance is rounded, so an event at 9:10 keeps its minutes
              ;; on another day.
              [from (+ (%span-from s) (if days? delta (%round delta)))])
         (%make-span days? from (+ from (- (%span-to s) (%span-from s)))))]
      [(stretch)
       (let* ([from (%span-from s)]
              [at (if (and (not days?) (= (div from 1440) (div (- (%span-to s) 1) 1440))) (on-day from) at)])
         (cond
           [(= at pressed) s]
           [days? (%make-span #t from (max (+ from 1) (+ 1 at)))]
           [else (%make-span #f from (max (+ from %quarter) (%round at)))]))])))

;; The start and end HELD's event takes over the span S, two plain dates or two
;; zoned date-times. A move keeps the event's length in seconds, and an end
;; alone goes to the clock time it was dragged to.
(define (%times held s)
  (let* ([o (%held-occurrence held)] [old (%held-span held)]
         [start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)]
         [moved (- (%span-from s) (%span-from old))]
         [grown (- (- (%span-to s) (%span-from s)) (- (%span-to old) (%span-from old)))])
    (define (at-least from to)
      (if (< (%seconds from) (%seconds to)) to (%plus from (* 60 %quarter))))
    (cond
      [(calendar/store:occurrence-all-day? o) (values (%date (%span-from s)) (%date (%span-to s)))]
      [else
       (let ([from (cond
                     [(= moved 0) start]
                     [(%span-days? old) (%moment (+ (%wall start) (* 1440 moved)))]
                     [else (%moment (%span-from s))])])
         (values from
           (at-least from
             (cond
               [(= grown 0) (%plus from (%length o))]
               [(%span-days? old)
                (if (= moved 0)
                    ;; An end at midnight is on the day after the last.
                    (%moment (+ (* 1440 (- (%span-to s) (if (= 0 (%minute end)) 0 1))) (%minute end)))
                    (%plus from (+ (%length o) (* 86400 grown))))]
               [(= moved 0) (%moment (%span-to s))]
               [else (%plus from (+ (%length o) (* 60 grown)))]))))])))

(define (%when-text time)
  (string-append (calendar/text:short-day (zoned-date-time->plain-date time)) ", "
    (calendar/text:time (%minute time))))

(define (%said held from to stretch?)
  (let ([title (%title held)]
        [day (lambda (date) (calendar/text:short-day date))])
    (cond
      [(calendar/store:occurrence-all-day? (%held-occurrence held))
       (let ([last (plain-date-add to (%days -1))])
         (cond
           [stretch? (string-append title " now ends " (day last) ".")]
           [(= (%day from) (%day last)) (string-append "Moved " title " to " (day from) ".")]
           [else (string-append "Moved " title " to " (day from) " – " (day last) ".")]))]
      [(not stretch?) (string-append "Moved " title " to " (%when-text from) ".")]
      [(= (%day (zoned-date-time->plain-date from)) (%day (zoned-date-time->plain-date to)))
       (string-append title " now ends " (calendar/text:time (%minute to)) ".")]
      [else (string-append title " now ends " (%when-text to) ".")])))

;; The ghost stays until the database has the change, so the event is never
;; drawn back where it was.
(define (%commit! v held s)
  (cond
    [(%span=? s (%held-span held)) (calendar/screen:set-ghost! #f)]
    [(%zone-changed? held)
     (calendar/screen:set-ghost! #f)
     (%say-zone-changed!)]
    [else
     (guard (c [#t (calendar/screen:set-ghost! #f) (raise c)])
       (let-values ([(from to) (%times held s)])
         (let* ([stretch? (= (%span-from s) (%span-from (%held-span held)))]
                [said (%said held from to stretch?)]
                [ref (calendar/confirm:change! (if stretch? "Change" "Move") (if stretch? "Change?" "Move?")
                       (%held-ref held) (%held-data held) (calendar/event:make-change #f #f #f from to #f #f) #f #f)])
           (calendar/screen:set-ghost! #f)
           (when ref
             (calendar/screen:tell! said)
             (let ([date (if (calendar/store:occurrence-all-day? (%held-occurrence held)) from (zoned-date-time->plain-date from))])
               (calendar/screen:point-at! v ref date (%title held))
               (calendar/page:follow! (%held-ref held) ref date (%title held)))))))]))

(define (make! v first last times dragged?)
  "Reads a new event from one line and adds it, its days and times those FIRST, LAST and TIMES say when the line names none, and puts point of V on it. DRAGGED? as for calendar/form:quick!."
  (let-values ([(ref date said) (calendar/form:quick! first last times dragged?)])
    (when ref
      (calendar/screen:tell! said)
      (calendar/screen:point-on! v ref date))))

;; A temporary KEYMAP lasts through its own keys and what it puts in the place
;; of quitting, which a quit key finds in the global keymap.
(define (%kept-by keymap)
  (lambda (found command)
    (or (eq? found keymap) (eq? command (tables:ref keymap keys:keyboard-quit #f)))))

(define (%end-drag!)
  (let ([drag %drag])
    (when drag
      (set! %drag #f)
      ((%gesture-end drag)))
    drag))

(define (press! posn)
  "Takes hold of what POSN is over on the grid, to move or stretch an event or make one."
  (let* ([v (views:posn-view posn)] [spot (and v (%spot posn v))])
    (when spot
      (layout:select! v)
      (when (%end-drag!) (calendar/screen:set-ghost! #f))
      (let* ([part (calendar/grid:spot-part spot)]
             [days? (calendar/grid:spot-days? spot)]
             [at (calendar/grid:spot-at spot)]
             [ref (calendar/grid:spot-ref spot)]
             [held (and (eq? part 'event) (%hold ref (%spot-date days? at)))])
        (when (or held (not (eq? part 'event)))
          (let ([drag (%make-gesture (web:current-client) v
                        (case part
                          [(empty) 'make]
                          [(event) (if (calendar/grid:spot-edge? spot) 'stretch 'move)]
                          [else 'count])
                        (if held (%span-days? (%held-span held)) days?)
                        at ref held #f #f #f)])
            (set! %drag drag)
            (%gesture-end-set! drag
              (keys:push-keymap! (web:current-client) drag-keymap (%kept-by drag-keymap)
                (lambda ()
                  (when (eq? %drag drag)
                    (set! %drag #f)
                    (calendar/screen:set-ghost! #f)))))))))))

(define (motion! posn)
  "Draws the ghost of what is held where the pointer is now."
  (let ([drag %drag])
    (when (and drag (eq? (%gesture-client drag) (web:current-client)) (not (eq? (%gesture-mode drag) 'count))
               (not (%gesture-refused? drag)))
      (let ([spot (%spot posn (%gesture-view drag))])
        ;; A timed event over the row of whole days stays where it was, and one
        ;; of whole days over the hours takes their day.
        (when (and spot (or (%gesture-days? drag) (not (calendar/grid:spot-days? spot))))
          (let* ([at (calendar/grid:spot-at spot)]
                 [at (if (and (%gesture-days? drag) (not (calendar/grid:spot-days? spot))) (div (floor at) 1440) at)]
                 [s (%dragged drag at)]
                 [before (or (%gesture-now drag) (and (%gesture-held drag) (%held-span (%gesture-held drag))))])
            (unless (and before (%span=? s before))
              (cond
                [(and (%gesture-held drag) (not (%may-change? (%gesture-held drag))))
                 (%gesture-refused?-set! drag #t)]
                [else
                 (%gesture-now-set! drag s)
                 (%draw! (%gesture-held drag) s)]))))))))

(define (release! posn)
  "Keeps what was dragged where POSN, the release, is, or puts it back off the grid."
  (let ([drag %drag])
    (when (and drag (eq? (%gesture-client drag) (web:current-client)))
      ;; A release over the grid that no longer finds its node, as one naming
      ;; a screen already redrawn, has a cell but no node, and keeps what was
      ;; last drawn.
      (let-values ([(column row) (views:posn-cell posn)])
        (cond
          [(not row)
           (%end-drag!)
           (calendar/screen:set-ghost! #f)]
          [else
           (motion! posn)
           (let ([s (%gesture-now drag)])
             (%end-drag!)
             (cond
               [(not s) (calendar/screen:set-ghost! #f)]
               [(eq? (%gesture-mode drag) 'make) (%make-dragged! (%gesture-view drag) s)]
               [else (%commit! (%gesture-view drag) (%gesture-held drag) s)]))])))))

(define (%make-dragged! v s)
  (if (%span-days? s)
      (make! v (%date (%span-from s)) (%date (- (%span-to s) 1)) #f #t)
      (let* ([date (%date (div (%span-from s) 1440))] [start (mod (%span-from s) 1440)])
        (make! v date date (cons start (+ start (- (%span-to s) (%span-from s)))) #t))))

(define (click!)
  "Ends a press that did not move. Returns what was pressed, open for an event, hidden for a count of those left out or day for an empty place, with the ref, date, minute and view it names, or five #f."
  (let ([drag (%end-drag!)])
    (if (not drag)
        (values #f #f #f #f #f)
        (let ([at (%gesture-at drag)] [days? (%gesture-days? drag)])
          (values (case (%gesture-mode drag)
                    [(count) 'hidden]
                    [(make) 'day]
                    [else 'open])
            (%gesture-ref drag) (%spot-date days? at) (if days? #f (mod (floor at) 1440)) (%gesture-view drag))))))

(define (make-at! posn)
  "Makes an event at the empty place POSN, a double click, is over."
  (let* ([v (views:posn-view posn)] [spot (and v (%spot posn v))])
    (when (and spot (eq? (calendar/grid:spot-part spot) 'empty))
      (layout:select! v)
      (let* ([days? (calendar/grid:spot-days? spot)]
             [at (calendar/grid:spot-at spot)]
             [date (%spot-date days? at)])
        (if days?
            (make! v date date #f #t)
            (let ([start (%floor (mod (floor at) 1440))])
              (make! v date date (cons start (+ start (calendar/form:duration))) #t)))))))

(define (cancel!)
  "Drops what is being dragged or moved by key, as it was."
  (cond
    [%drag
     (%end-drag!)
     (calendar/screen:set-ghost! #f)]
    [%nudge
     (let ([nudge %nudge])
       (set! %nudge #f)
       ((%gesture-end nudge))
       (calendar/screen:set-ghost! #f)
       (let* ([held (%gesture-held nudge)] [o (%held-occurrence held)])
         (calendar/screen:point-on! (%gesture-view nudge) (%held-ref held) (calendar/store:start-date o))))]))

(define (%nudge-start! v)
  (let-values ([(ref date) (calendar/screen:event-at v)])
    (let ([held (and ref (%hold ref date))])
      (cond
        [(not held) (ask:message "No event here") #f]
        [(not (%may-change? held)) #f]
        [else
         (let ([nudge (%make-gesture (web:current-client) v 'move (%span-days? (%held-span held))
                        #f (%held-ref held) held (%held-span held) #f #f)])
           (set! %nudge nudge)
           (%gesture-end-set! nudge
             (keys:push-keymap! (web:current-client) nudge-keymap
               (%kept-by nudge-keymap)
               (lambda () (when (eq? %nudge nudge) (finish!)))))
           nudge)]))))

(define (%nudged nudge kind n)
  (let* ([s (%gesture-now nudge)] [from (%span-from s)] [to (%span-to s)] [days? (%span-days? s)]
         [step (if (< n 0) (- %quarter) %quarter)])
    (case kind
      [(minutes)
       (and (not days?)
            (let ([moved (%past-gap (+ from (* n %quarter)) step)])
              (%make-span #f moved (+ moved (- to from)))))]
      [(days) (let ([by (if days? n (* n 1440))])
                (%make-span days? (+ from by) (+ to by)))]
      [(end) (and (not days?) (%make-span #f from (%past-gap (max (+ from %quarter) (+ to (* n %quarter))) step)))])))

(define (nudge! v kind n)
  "Moves the ghost of the event at point of V by N quarter hours, for minutes and end, or N days, for days; end moves only the end."
  (let ([nudge (or (and %nudge (eq? (%gesture-view %nudge) v) %nudge) (%nudge-start! v))])
    (cond
      [(not nudge) (void)]
      [(%zone-changed? (%gesture-held nudge))
       (cancel!)
       (%say-zone-changed!)]
      [else
       (let ([s (%nudged nudge kind n)])
         (cond
           [(not s) (ask:message "An event of whole days moves by days")]
           [else
            (%gesture-now-set! nudge s)
            (%draw! (%gesture-held nudge) s)
            (%show-ghost! v s)
            (ask:message (%nudge-said (%gesture-held nudge) s))]))])))

(define (%nudge-said held s)
  (string-append (%title held) ": "
    (if (%span-days? s)
        (calendar/text:short-day (%date (%span-from s)))
        (let ([start (mod (%span-from s) 1440)])
          (string-append (calendar/text:short-day (%date (div (%span-from s) 1440))) ", "
            (calendar/text:range start (+ start (- (%span-to s) (%span-from s)))))))
    " · RET saves, C-g puts it back"))

;; A ghost moved past the days shown turns the page to them.
(define (%show-ghost! v s)
  (let* ([date (%date (if (%span-days? s) (%span-from s) (div (%span-from s) 1440)))]
         [minute (if (%span-days? s) 0 (mod (%span-from s) 1440))])
    (unless (calendar/screen:shows? date (calendar/screen:narrow? v (web:current-client)))
      (calendar/screen:go-to! v date minute))))

(define (finish!)
  "Saves where the event being moved by key stands."
  (let ([nudge %nudge])
    (when nudge
      (set! %nudge #f)
      ((%gesture-end nudge))
      (%commit! (%gesture-view nudge) (%gesture-held nudge) (%gesture-now nudge)))))
