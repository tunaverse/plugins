#!tuna
(plugin (calendar grid))
(import (calendar text) (calendar lanes) (calendar store) (calendar event) (buffers) (document) (views) (icons) (tables) (web) (haml)
        (only (datetime) iso8601->plain-date plain-date? plain-date=? plain-date<? plain-date-add plain-date-day plain-date->iso8601
              plain-date-until span span-days zoned-date-time->plain-date zoned-date-time-hour zoned-date-time-minute
              zoned-date-time-instant instant-seconds))

(tables:define-table event-keymap "Clicks on an event, and keys with point on it.")
(tables:define-table cell-keymap "Clicks on the empty hours of a day and on its row of whole days.")

(define-record-type (ghost make-ghost ghost?)
  (sealed #t)
  (fields (immutable date ghost-date) (immutable start ghost-start) (immutable end ghost-end)
          (immutable title ghost-title) (immutable color ghost-color) (immutable origin ghost-origin)))

;; An event's cells are five minutes, so its bottom edge can be told from its
;; body however short it is.
(define %cell-minutes 5)

;; A bar's days are a share of its cells, which divides by every number of
;; days a week shows.
(define %bar-cells 420)

(define %most-bar-rows 3)

(define (%cells length) (div (+ (max length 15) (- %cell-minutes 1)) %cell-minutes))

;; What the pointer takes hold of lies over a box's words and holds none, so a
;; place in the words is named by their node, not by the grid.
(define (%grip keymap columns rows)
  (haml (:div.calendar-grip ([data-tuna-at (views:grid-mark keymap #f columns rows)]))))

(define (%words numbers)
  (and (pair? numbers)
       (fold-left (lambda (text n) (string-append text " " (number->string n)))
         (number->string (car numbers)) (cdr numbers))))

(define-record-type (spot %make-spot spot?)
  (sealed #t)
  (fields (immutable part spot-part) (immutable days? spot-days?) (immutable at spot-at)
          (immutable ref spot-ref) (immutable edge? spot-edge?)))

(define (spot-at-posn posn narrow?)
  "Returns the spot POSN, a place of a mouse key in a view of the grid, is over, or #f off the grid. NARROW? says the view's page shows three days."
  (let ([node (views:posn-node posn)])
    (let-values ([(column row) (views:posn-cell posn)])
      (define (attribute name) (document:node-attribute node name #f))
      (define (day name) (calendar/event:day-number (iso8601->plain-date (attribute name))))
      (define (minute part from ref edge?)
        (%make-spot part #f (+ (* 1440 (day 'day)) from (/ %cell-minutes 2)) ref edge?))
      (define (whole-days part ref) (%make-spot part #t (day 'day) ref #f))
      (define (ref) (cons (attribute 'id) (attribute 'instance)))
      (case (and node row (document:node-kind node))
        [(calendar/grid:%column) (minute 'empty (* %cell-minutes row) #f #f)]
        [(calendar/grid:%event)
         ;; The last two cells stretch, one for a quarter hour, but not on a
         ;; day the event goes on past.
         (let ([length (attribute 'length)])
           (minute 'event (+ (attribute 'start) (* %cell-minutes row)) (ref)
             (and (not (attribute 'goes-on)) (>= row (- (%cells length) (if (<= length 15) 1 2))))))]
        [(calendar/grid:%more)
         (minute 'count (+ (attribute 'start) (* %cell-minutes row)) (cdr (car (reverse (attribute 'hidden)))) #f)]
        [(calendar/grid:%slot) (whole-days 'empty #f)]
        [(calendar/grid:%bar-more) (whole-days 'count (attribute 'hidden))]
        [(calendar/grid:%bar)
         (let* ([days (attribute (if narrow? 'near-cols 'cols))]
                [share (* days (/ (+ column 1/2) %bar-cells))])
           (%make-spot 'event #t
             (+ (day (if narrow? 'near-day 'day)) (min (- days 1) (exact (floor share))))
             (ref)
             ;; A bar stretches by the last quarter of its last day.
             (and (>= share (- days 1/4)) (not (attribute (if narrow? 'near-after 'after))))))]
        [else #f]))))

(define (%attribute node key default) (document:node-attribute node key default))

(define (%days n) (span [days n]))

(define (%iso date) (plain-date->iso8601 date))

(define (%index date first) (span-days (plain-date-until first date)))

(define (%seconds time) (instant-seconds (zoned-date-time-instant time)))

(define (%minute time) (+ (* 60 (zoned-date-time-hour time)) (zoned-date-time-minute time)))

(define (%long? o)
  (or (calendar/store:occurrence-all-day? o)
      (>= (- (%seconds (calendar/store:occurrence-end o)) (%seconds (calendar/store:occurrence-start o))) 86400)))

(define (%start-date o) (calendar/store:start-date o))

(define (%last-date o)
  (let ([end (calendar/store:occurrence-end o)])
    (cond
      [(plain-date? end) (plain-date-add end (%days -1))]
      [(= 0 (%minute end))
       (let ([date (plain-date-add (zoned-date-time->plain-date end) (%days -1))])
         (if (plain-date<? date (%start-date o)) (%start-date o) date))]
      [else (zoned-date-time->plain-date end)])))

(define (%past? o now-seconds today)
  (if (calendar/store:occurrence-all-day? o)
      (plain-date<? (%last-date o) today)
      (<= (%seconds (calendar/store:occurrence-end o)) now-seconds)))

(define (%status o)
  (case (calendar/store:occurrence-answer o)
    [(declined) "declined"]
    [(tentative) "tentative"]
    [(unanswered) "invite"]
    [else #f]))

(define (%state o)
  (let ([state (calendar/store:occurrence-state o)])
    (and state (symbol->string state))))

(define (%ref-attributes o)
  (let ([ref (calendar/store:occurrence-ref o)])
    (list (cons 'id (car ref)) (cons 'instance (cdr ref)))))

(define (%ref-text o)
  (let ([ref (calendar/store:occurrence-ref o)])
    (format "~a ~a" (car ref) (cdr ref))))

(define (%color o) (calendar/store:calendar-color (calendar/store:occurrence-calendar o)))

(define (%key . parts) (apply format "~a ~a ~a" parts))

(define (%atom-text node)
  (let ([place (%attribute node 'place "")])
    (string-append (%attribute node 'name "") (if (string=? place "") "" (string-append ", " place)) "\n")))

(define (%icon name label) (icons:icon name label))

(define (%marks node)
  (let ([status (%attribute node 'status #f)] [state (%attribute node 'state #f)])
    (haml
      (when (equal? state "waiting") (haml (:span.calendar-mark ([title "Not sent yet"]) (%icon 'cloud-upload "not sent yet"))))
      (when (equal? state "refused") (haml (:span.calendar-mark ([title "The server refused this change"]) "⚠")))
      (when (equal? state "conflict") (haml (:span.calendar-mark ([title "A question waits"]) (%icon 'git-compare "a question waits"))))
      (when (equal? status "invite") (haml (:span.calendar-mark ([title "Not answered"]) (%icon 'mail "invitation"))))
      (when (equal? status "tentative") (haml (:span.calendar-mark ([title "Maybe"]) (%icon 'question "maybe"))))
      (when (%attribute node 'repeats #f)
        (haml (:span.calendar-mark.calendar-repeats ([title "Repeats"]) (%icon 'sync "repeats")))))))

(define (%draw-event node view)
  (let ([length (%attribute node 'length 60)] [place (%attribute node 'place "")]
        [ghost? (%attribute node 'ghost #f)])
    (haml (:div.calendar-event
            ([data-color (%attribute node 'color "blue")]
             [data-status (%attribute node 'status #f)]
             [data-state (%attribute node 'state #f)]
             [data-past (%attribute node 'past #f)]
             [data-short (and (< length 45) #t)]
             [data-ghost ghost?]
             [data-origin (%attribute node 'origin #f)]
             [data-bare (%attribute node 'bare #f)]
             [data-gone (%attribute node 'gone #f)]
             [title (%attribute node 'name "")]
             [style "--calendar-start:" (number->string (%attribute node 'start 0))
                    ";--calendar-length:" (number->string length)
                    ";--calendar-lane:" (number->string (%attribute node 'lane 0))
                    ";--calendar-lanes:" (number->string (%attribute node 'lanes 1))
                    ";--calendar-span:" (number->string (%attribute node 'span 1))])
            (:div.calendar-event-words
              (:div.calendar-event-title (%marks node) (%attribute node 'title ""))
              (:div.calendar-event-time (%attribute node 'time ""))
              (unless (string=? place "") (haml (:div.calendar-event-where place))))
            (unless ghost? (%grip event-keymap 1 (%cells length)))))))

(define (%draw-group node view)
  (haml (:div.calendar-group ([data-over (%attribute node 'over #f)]
                              [style "--calendar-depth:" (number->string (%attribute node 'depth 0))])
          (views:draw-children view node))))

;; The count stands in a box of its group's width, so the stylesheet picks
;; the same count for both, over the later groups.
(define (%draw-more node view)
  (haml (:div.calendar-group.calendar-group-count
          ([data-over (%attribute node 'over #f)]
           [style "--calendar-depth:" (number->string (%attribute node 'depth 0))])
          (:div.calendar-more
            ([style "--calendar-start:" (number->string (%attribute node 'start 0))
                    ";--calendar-length:" (number->string (%attribute node 'height 60))])
            (map (lambda (count)
                   (haml (:span ([data-for (number->string (car count))]) "+" (number->string (cdr count)))))
              (%attribute node 'counts '()))
            (%grip event-keymap 1 (%cells (%attribute node 'height 60)))))))

(define (%draw-slot node view)
  (haml (:div.calendar-slot ([data-near (and (%attribute node 'near-col #f) #t)]
                             [data-extra (%attribute node 'extra #f)]
                             [data-tuna-at (views:grid-mark cell-keymap #f 1 1)]
                             [style "--calendar-col:" (number->string (%attribute node 'col 0))
                                    ";--calendar-near-col:" (number->string (or (%attribute node 'near-col #f) 0))
                                    ";--calendar-rows:" (number->string (%attribute node 'rows 1))]))))

(define (%draw-bar-more node view)
  (haml (:div.calendar-bar-more ([data-near (and (%attribute node 'near-col #f) #t)]
                                 [data-extra (%attribute node 'extra #f)]
                                 [style "--calendar-col:" (number->string (%attribute node 'col 0))
                                        ";--calendar-near-col:" (number->string (or (%attribute node 'near-col #f) 0))])
          "+" (number->string (%attribute node 'count 0)) " more"
          (%grip event-keymap 1 1))))

(define (%draw-daymark node view)
  (haml (:div.calendar-daymark ([style "--calendar-start:" (number->string (%attribute node 'start 480))]
                                [aria-label "No event"]))))

(define (%draw-dayhead node view)
  (haml (:div.calendar-dayhead ([data-today (%attribute node 'today #f)] [data-near (%attribute node 'near #f)]
                                [data-extra (%attribute node 'extra #f)])
          (:span.calendar-dayhead-name (%attribute node 'name ""))
          (:span.calendar-dayhead-number (%attribute node 'number ""))
          (when (%attribute node 'today #f) (haml (:span.calendar-dayhead-today "today"))))))

(define (%draw-bar node view)
  (haml (:div.calendar-bar
          ([data-color (%attribute node 'color "blue")]
           [data-status (%attribute node 'status #f)]
           [data-state (%attribute node 'state #f)]
           [data-past (%attribute node 'past #f)]
           [data-ghost (%attribute node 'ghost #f)]
           [data-origin (%attribute node 'origin #f)]
           [data-gone (%attribute node 'gone #f)]
           [data-continues-before (%attribute node 'before #f)] [data-continues-after (%attribute node 'after #f)]
           [data-near (and (%attribute node 'near-col #f) #t)]
           [data-extra (%attribute node 'extra #f)]
           [data-near-before (%attribute node 'near-before #f)] [data-near-after (%attribute node 'near-after #f)]
           [style "--calendar-col:" (number->string (%attribute node 'col 0))
                  ";--calendar-cols:" (number->string (%attribute node 'cols 1))
                  ";--calendar-row:" (number->string (%attribute node 'row 0))
                  ";--calendar-near-col:" (number->string (or (%attribute node 'near-col #f) 0))
                  ";--calendar-near-cols:" (number->string (%attribute node 'near-cols 1))]
           [title (%attribute node 'title "")])
          (%marks node) (%attribute node 'title "")
          (unless (%attribute node 'ghost #f) (%grip event-keymap %bar-cells 1)))))

;; The hour label under the now label gives way to it, but in a narrow view
;; without today, where the stylesheet hides the now label.
(define (%draw-gutter node view)
  (let ([now (%attribute node 'now #f)])
    (haml (:div.calendar-gutter ([data-near (%attribute node 'near #f)])
            (map (lambda (h)
                   (haml (:div.calendar-hour ([style "--calendar-start:" (number->string (* 60 h))]
                                              [data-under-now (and now (<= (abs (- (* 60 h) now)) 25))])
                           (when (> h 0) (haml (:span (calendar/text:time (* 60 h))))))))
              (iota 24))
            (when now
              (haml (:div.calendar-now-label ([style "--calendar-start:" (number->string now)])
                      (calendar/text:time now))))))))

(define (%draw-now node view)
  (haml (:div.calendar-now ([aria-label (string-append "Now, " (calendar/text:time (%attribute node 'start 0)))]
                            [style "--calendar-start:" (number->string (%attribute node 'start 0))]))))

(define (%draw-column node view)
  (haml (:div.calendar-column ([data-today (%attribute node 'today #f)] [data-near (%attribute node 'near #f)]
                               [data-extra (%attribute node 'extra #f)]
                               [data-tuna-at (views:grid-mark cell-keymap #f 1 (div 1440 %cell-minutes))])
          (views:draw-children view node))))

(define (%draw-top node view)
  (haml (:div.calendar-top (:div.calendar-corner) (views:draw-children view node))))

(define (%draw-week node view)
  (haml (:div.calendar-week ([data-days (number->string (%attribute node 'days 7))]
                             [data-rows (number->string (%attribute node 'rows 1))]
                             [data-twelve (%attribute node 'twelve #f)])
          (views:draw-children view node))))

(define (%draw-root node view) (haml (:div.calendar (views:draw-children view node))))

(buffers:define-kind %event (content atom) (text %atom-text) (draw %draw-event) (keymap event-keymap))
(buffers:define-kind %group (content nodes) (draw %draw-group))
;; Counts are not what a region copies.
(buffers:define-kind %more (content atom) (text (lambda (node) "")) (draw %draw-more) (keymap event-keymap))
(buffers:define-kind %bar-more (content atom) (text (lambda (node) "")) (draw %draw-bar-more) (keymap event-keymap))
(buffers:define-kind %slot (content nodes) (stops none) (whole) (draw %draw-slot))
(buffers:define-kind %daymark (content atom) (text (lambda (node) "")) (draw %draw-daymark))
(buffers:define-kind %dayhead (content atom)
  (text (lambda (node) (format "~a ~a\n" (%attribute node 'name "") (%attribute node 'number ""))))
  (draw %draw-dayhead))
(buffers:define-kind %bar (content atom) (text %atom-text) (draw %draw-bar) (keymap event-keymap))
;; An atom takes a cursor, but a node with no stops inside does not.
(buffers:define-kind %gutter (content nodes) (stops none) (whole) (draw %draw-gutter))
(buffers:define-kind %now (content nodes) (stops none) (whole) (draw %draw-now))
(buffers:define-kind %ghost (content nodes) (stops none) (whole)
  (draw (lambda (node view) (haml (:div.calendar-ghost (views:draw-children view node))))))
(buffers:define-kind %column (content nodes) (draw %draw-column))
(buffers:define-kind %top (content nodes) (draw %draw-top))
(buffers:define-kind %week (content nodes) (whole) (draw %draw-week))
(buffers:define-kind root (content nodes) (draw %draw-root))

(define (empty)
  "Returns the datum of a calendar with nothing drawn yet."
  (root '()))

(define (%segments o)
  "Returns the timed parts O has on the days it touches, each a list of the date, the start and end minutes, whether it goes on from the day before and whether it goes on into the next."
  (let* ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)]
         [first (%start-date o)] [last (zoned-date-time->plain-date end)]
         [from (%minute start)] [to (%minute end)])
    (if (plain-date=? first last)
        ;; A clock turned back can end an event before it starts on the wall.
        (list (list first from (if (< to from) (+ from (div (- (%seconds end) (%seconds start)) 60)) to) #f #f))
        (cons (list first from 1440 #f (> to 0))
          (if (= to 0) '() (list (list last 0 to #t #f)))))))

(define (%time-text o)
  (calendar/text:range (%minute (calendar/store:occurrence-start o)) (%minute (calendar/store:occurrence-end o))))

(define (%origin? o ghost)
  (and ghost (equal? (ghost-origin ghost) (calendar/store:occurrence-ref o))))

(define (%event-datum o segment box lanes now-seconds today ghost)
  (let-values ([(date start end continued? goes-on?) (apply values segment)])
    (let ([lane (calendar/lanes:box-lane box)])
      (%event
        (append
          (list (cons 'key (%key "e" (%ref-text o) (%iso date)))
                (cons 'day (%iso date)) (cons 'start start) (cons 'length (- end start))
                (cons 'continued continued?) (cons 'goes-on goes-on?)
                (cons 'lane lane) (cons 'lanes lanes) (cons 'span (calendar/lanes:box-span box))
                (cons 'bare (calendar/lanes:box-bare? box))
                (cons 'gone (%words (calendar/lanes:gone lanes lane)))
                (cons 'origin (%origin? o ghost))
                (cons 'color (%color o)) (cons 'status (%status o)) (cons 'state (%state o))
                (cons 'past (%past? o now-seconds today))
                (cons 'repeats (calendar/store:occurrence-repeats? o))
                (cons 'name (calendar/store:occurrence-title o))
                (cons 'title (if continued?
                                 (string-append "… " (calendar/store:occurrence-title o))
                                 (calendar/store:occurrence-title o)))
                (cons 'time (%time-text o))
                (cons 'place (calendar/store:occurrence-place o)))
          (%ref-attributes o))))))

(define (%minutes-end part) (max (cadddr part) (+ (caddr part) 15)))

;; The count of a group's left out boxes stands as long as they do. For each
;; count of lanes of room it also names the first of them.
(define (%more-datum date group parts)
  (let* ([lanes (calendar/lanes:group-lanes group)]
         [over (calendar/lanes:over lanes)]
         [boxes (calendar/lanes:group-boxes group)]
         [past (lambda (k) (filter (lambda (box) (>= (calendar/lanes:box-lane box) (- k 1))) boxes))]
         [part (lambda (box) (vector-ref parts (calendar/lanes:box-index box)))]
         [left-out (map part (past (car over)))]
         [start (apply min (map caddr left-out))])
    (%more
      (list (cons 'key (%key "p" (%ref-text (car (part (car boxes)))) (%iso date)))
            (cons 'day (%iso date))
            (cons 'depth (calendar/lanes:group-depth group))
            (cons 'over (%words over))
            (cons 'start start)
            ;; The box is never shorter than a finger's target, which is half
            ;; an hour, and its cells must keep to the hours' scale.
            (cons 'height (max 30 (- (apply max (map %minutes-end left-out)) start)))
            (cons 'counts (map (lambda (k) (cons k (length (past k)))) over))
            (cons 'hidden (map (lambda (k) (cons k (calendar/store:occurrence-ref (car (part (car (past k)))))))
                            over))))))

(define (%column-events date timed now-seconds today ghost)
  (let* ([parts (list->vector
                  (filter (lambda (part) (plain-date=? date (cadr part)))
                    (apply append (map (lambda (o) (map (lambda (s) (cons o s)) (%segments o))) timed))))]
         [groups (calendar/lanes:groups
                   (map (lambda (part) (cons (caddr part) (cadddr part))) (vector->list parts)))])
    (append
      (map (lambda (group)
             (let* ([lanes (calendar/lanes:group-lanes group)]
                    [events (map (lambda (box)
                                   (let ([part (vector-ref parts (calendar/lanes:box-index box))])
                                     (%event-datum (car part) (cdr part) box lanes now-seconds today ghost)))
                              (calendar/lanes:group-boxes group))]
                    [first (car (vector-ref parts (calendar/lanes:box-index (car (calendar/lanes:group-boxes group)))))])
               (apply %group (list (cons 'key (%key "g" (%ref-text first) (%iso date)))
                                   (cons 'depth (calendar/lanes:group-depth group))
                                   (cons 'over (%words (calendar/lanes:over lanes))))
                 events)))
        groups)
      (map (lambda (group) (%more-datum date group parts))
        (filter (lambda (group) (pair? (calendar/lanes:over (calendar/lanes:group-lanes group)))) groups)))))

(define (%bar-title o)
  (if (calendar/store:occurrence-all-day? o)
      (calendar/store:occurrence-title o)
      (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)])
        (format "~a · ~a ~a – ~a ~a" (calendar/store:occurrence-title o)
          (calendar/text:short-weekday (%start-date o)) (calendar/text:time (%minute start))
          (calendar/text:short-weekday (zoned-date-time->plain-date end)) (calendar/text:time (%minute end))))))

(define (%columns o first count)
  (cons (max 0 (%index (%start-date o) first)) (min count (+ 1 (%index (%last-date o) first)))))

(define (%bar-datum o columns row hidden? first near near-count now-seconds today ghost)
  (let* ([col (car columns)] [beyond (cdr columns)]
         [start (%index (%start-date o) first)] [end (+ 1 (%index (%last-date o) first))]
         [wide (max 0 (- (min beyond 7) col))]
         [near-from (max 0 (- col near))] [near-to (min near-count (- beyond near))])
    (%bar
      (append
        (list (cons 'key (%key "b" (%ref-text o) ""))
              (cons 'day (%iso (plain-date-add first (%days col))))
              (cons 'near-day (%iso (plain-date-add first (%days (+ near near-from)))))
              ;; Point on the bar keeps any day it covers.
              (cons 'last (%iso (%last-date o)))
              (cons 'name (calendar/store:occurrence-title o))
              (cons 'title (%bar-title o))
              (cons 'place (calendar/store:occurrence-place o))
              (cons 'color (%color o)) (cons 'status (%status o)) (cons 'state (%state o))
              (cons 'past (%past? o now-seconds today))
              (cons 'repeats (calendar/store:occurrence-repeats? o))
              (cons 'origin (%origin? o ghost))
              (cons 'col col) (cons 'cols (max 1 wide)) (cons 'row row)
              (cons 'gone hidden?)
              (cons 'extra (= wide 0))
              (cons 'before (< start 0)) (cons 'after (> end 7))
              (cons 'near-col (and (< near-from near-to) near-from))
              (cons 'near-cols (max 1 (- near-to near-from)))
              (cons 'near-before (< start near)) (cons 'near-after (> end (+ near near-count))))
        (%ref-attributes o)))))

(define (%bar-datums long first count near near-count now-seconds today ghost)
  (let* ([shown (filter (lambda (o) (let ([c (%columns o first count)]) (< (car c) (cdr c)))) long)]
         [ordered (list-sort (lambda (a b)
                               (let ([ca (%columns a first count)] [cb (%columns b first count)])
                                 (or (< (car ca) (car cb)) (and (= (car ca) (car cb)) (> (cdr ca) (cdr cb))))))
                    shown)]
         [columns (map (lambda (o) (%columns o first count)) ordered)]
         [rows (calendar/lanes:rows columns)]
         [taken (fold-left (lambda (most row) (max most (+ row 1))) 0 rows)]
         [capped? (> taken %most-bar-rows)]
         [hidden? (lambda (row) (and capped? (>= row (- %most-bar-rows 1))))]
         [bars (map (lambda (o c row) (%bar-datum o c row (hidden? row) first near near-count now-seconds today ghost))
                 ordered columns rows)])
    (values bars
      (if capped?
          (filter values
            (map (lambda (i)
                   (let ([left (filter (lambda (entry) (and (hidden? (cddr entry)) (<= (car entry) i) (< i (cadr entry))))
                                 (map (lambda (o c row) (cons* (car c) (cdr c) row)) ordered columns rows))]
                         [date (plain-date-add first (%days i))])
                     (and (pair? left)
                          (%bar-more
                            (list (cons 'key (%key "n" (%iso date) ""))
                                  (cons 'day (%iso date))
                                  (cons 'col i)
                                  (cons 'near-col (and (>= i near) (< i (+ near near-count)) (- i near)))
                                  (cons 'extra (>= i 7))
                                  (cons 'count (length left))
                                  (cons 'hidden
                                    (calendar/store:occurrence-ref
                                      (find (lambda (o)
                                              (let ([c (%columns o first count)])
                                                (and (<= (car c) i) (< i (cdr c))
                                                     (hidden? (cdr (assq o (map cons ordered rows)))))))
                                        ordered))))))))
              (iota count)))
          '())
      (if capped? %most-bar-rows (max 1 taken))
      (map (lambda (c row) (cons* (car c) (cdr c) row)) columns rows)
      capped?)))

(define (%covers? o date)
  (and (not (plain-date<? (%last-date o) date)) (not (plain-date<? date (%start-date o)))))

(define (%ghost-datum ghost date)
  (let ([start (ghost-start ghost)] [end (ghost-end ghost)] [title (ghost-title ghost)])
    (define (part from to continued?)
      (%ghost '((key . "x"))
        (%event (list (cons 'key "xe") (cons 'start from) (cons 'length (- to from))
                      (cons 'color (ghost-color ghost)) (cons 'ghost #t) (cons 'name title)
                      (cons 'title (if continued? (string-append "… " title) title))
                      (cons 'time (calendar/text:range start end)) (cons 'place "")))))
    (cond
      [(not start) #f]
      [(plain-date=? date (ghost-date ghost)) (part start (min end 1440) #f)]
      [(and (> end 1440) (plain-date=? date (plain-date-add (ghost-date ghost) (%days 1))))
       (part 0 (min (- end 1440) 1440) #t)]
      [else #f])))

;; A ghost bar takes a row that is there, so the hours below do not move.
(define (%ghost-bar ghost first count near near-count rows bars)
  (let ([start (ghost-start ghost)] [title (ghost-title ghost)] [color (ghost-color ghost)])
    (let* ([col (%index (ghost-date ghost) first)] [beyond (+ col (or (ghost-end ghost) 0))])
      (if (or start (>= col count) (<= beyond 0))
          '()
          (let* ([col (max 0 col)] [beyond (min count beyond)]
                 [row (or (find (lambda (r)
                                  (not (exists (lambda (b)
                                                 (and (= (cddr b) r) (< col (cadr b)) (< (car b) beyond)))
                                         bars)))
                            (iota rows))
                          0)]
                 [near-from (max 0 (- col near))] [near-to (min near-count (- beyond near))])
            (list
              (%ghost '((key . "xb"))
                (%bar (list (cons 'key "xbb") (cons 'title title) (cons 'color color) (cons 'ghost #t)
                            (cons 'col col) (cons 'cols (max 1 (- (min beyond 7) col))) (cons 'row row)
                            (cons 'extra (>= col 7))
                            (cons 'near-col (and (< near-from near-to) near-from))
                            (cons 'near-cols (max 1 (- near-to near-from))))))))))))

(define (%slot-datum date i near near-count rows)
  (%slot (list (cons 'key (%key "s" (%iso date) "")) (cons 'day (%iso date)) (cons 'col i)
               (cons 'near-col (and (>= i near) (< i (+ near near-count)) (- i near)))
               (cons 'extra (>= i 7)) (cons 'rows rows))))

(define (week dates today now-minute now-seconds near near-count occurrences ghost)
  "Returns the datum of the days DATES, the first seven of them the week or the one day, TODAY at the minute NOW-MINUTE, its events OCCURRENCES. In a narrow view NEAR-COUNT days from the one numbered NEAR show. GHOST, a ghost or #f, is where an event would land."
  (let*-values ([(first count) (values (car dates) (length dates))]
                [(wide-count) (values (if (= near-count 1) 1 7))]
                [(long timed) (partition %long? occurrences)]
                [(near?) (values (lambda (i) (and (>= i near) (< i (+ near near-count)))))]
                [(bars bar-mores bar-rows taken capped?)
                 (%bar-datums long first count near near-count now-seconds today ghost)])
    (apply %week (list (cons 'key "w") (cons 'days wide-count) (cons 'twelve (eqv? (calendar/text:clock) 12))
                       (cons 'rows bar-rows))
      (append
        (list
          (apply %top '((key . "t"))
            (append
              (map (lambda (date i)
                     (%dayhead (list (cons 'key (%key "h" (%iso date) ""))
                                     (cons 'day (%iso date))
                                     (cons 'name (if (= wide-count 1) (calendar/text:weekday date) (calendar/text:short-weekday date)))
                                     (cons 'number (number->string (plain-date-day date)))
                                     (cons 'today (plain-date=? date today))
                                     (cons 'near (near? i))
                                     (cons 'extra (>= i wide-count)))))
                dates (iota count))
              (map (lambda (date i) (%slot-datum date i near near-count bar-rows)) dates (iota count))
              bars
              bar-mores
              (if ghost
                  (%ghost-bar ghost first count near near-count
                    (if capped? (- %most-bar-rows 1) bar-rows) taken)
                  '())))
          (%gutter (list (cons 'key "g")
                         (cons 'now (and (exists (lambda (d) (plain-date=? d today)) dates) now-minute))
                         (cons 'near (exists (lambda (d i) (and (near? i) (plain-date=? d today))) dates (iota count))))))
        (map (lambda (date i)
               (let* ([today? (plain-date=? date today)]
                      [events (%column-events date timed now-seconds today ghost)]
                      [free? (and (null? events) (not (exists (lambda (o) (%covers? o date)) long)))]
                      [ahead? (and today?
                                   (exists (lambda (o) (> (%seconds (calendar/store:occurrence-end o)) now-seconds))
                                     (filter (lambda (o) (%covers? o date)) timed)))]
                      [ghost (and ghost (%ghost-datum ghost date))])
                 (apply %column (list (cons 'key (%key "c" (%iso date) "")) (cons 'day (%iso date)) (cons 'today today?)
                                      (cons 'near (near? i)) (cons 'extra (>= i wide-count)))
                   (append
                     (if (or free? (and today? (not ahead?)))
                         (list (%daymark (list (cons 'key (%key "m" (%iso date) ""))
                                               (cons 'day (%iso date))
                                               (cons 'start (if today? (* 60 (div now-minute 60)) 480)))))
                         '())
                     events
                     (if today? (list (%now (list (cons 'key "n") (cons 'start now-minute)))) '())
                     (if ghost (list ghost) '())))))
          dates (iota count))))))
