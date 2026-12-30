#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (calendar) (calendar store) (calendar screen)
        (calendar-test events) (calendar-test browser)
        (buffers) (document) (views) (layout) (minibuffer) (command-picker) (completion) (codicons) (design-tokens) (sqlite)
        (only (datetime) make-plain-date plain-date->iso8601 zoned-date-time->plain-date zoned-date-time-hour
              zoned-date-time-minute))

(putenv "TZ" "Europe/London")

(define add! calendar-test/events:add!)
(define (at month d hour minute) (calendar-test/events:at month d hour minute))
(define (day month d) (calendar-test/events:day month d))

(add! "Standup" (at 3 8 9 0) (at 3 8 9 15))
(add! "Lunch with Ana" (at 3 10 12 30) (at 3 10 13 30))
(add! "Lisbon" (day 3 8) (day 3 10))
(add! "Friday walk" (at 3 12 16 0) (at 3 12 17 0))

;; Tall enough that every time dragged to is in sight.
(define page (calendar-test/browser:open 1600 1300))
(define (wait-until thunk) (test-runner:wait-until thunk))
(define (query selector) (calendar-test/browser:query page selector))
(define (shown selector) (calendar-test/browser:shown page selector))
(define (text element) (calendar-test/browser:text element))
(define (box element) (calendar-test/browser:box element))
(define (press! keys) (test-browser:press! page keys))
(define (type! text) (test-browser:type! page text))
(define (settle!) (test-browser:wait-for-applied page))

(calendar-test/browser:open-calendar! page)
(calendar-test/browser:jump! page "8 mar 2027")
(wait-until (lambda () (equal? "8 – 14 March 2027, week 10" (calendar-test/browser:title page))))

(define (occurrence title)
  (find (lambda (o) (string=? title (calendar/store:occurrence-title o)))
    (calendar/store:events (day 3 1) (day 5 1))))

(define (when-is title)
  (let ([o (occurrence title)])
    (and o
         (let ([start (calendar/store:occurrence-start o)] [end (calendar/store:occurrence-end o)]
               [clock (lambda (t) (+ (* 60 (zoned-date-time-hour t)) (zoned-date-time-minute t)))])
           (if (calendar/store:occurrence-all-day? o)
               (list (plain-date->iso8601 start) (plain-date->iso8601 end))
               (list (plain-date->iso8601 (zoned-date-time->plain-date start)) (clock start) (clock end)))))))

;; The column of the day N days after Monday the 8th.
(define (column n) (list-ref (shown ".calendar-column") n))

(define (spot n minute)
  (let ([b (box (column n))])
    (cons (+ (rectangle-x b) (/ (rectangle-width b) 2)) (+ (rectangle-y b) (* (rectangle-height b) (/ minute 1440)) 1))))

(define (titled selector title)
  (find (lambda (e) (equal? title (test-browser:call (lambda () (element-attribute e "title"))))) (shown selector)))

(define (mouse! type at buttons . clicks)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchMouseEvent"
        (list (cons "type" type) (cons "x" (inexact (car at))) (cons "y" (inexact (cdr at))) (cons "button" "left")
              (cons "buttons" buttons) (cons "clickCount" (if (null? clicks) 1 (car clicks))))))))

(define (down! at)
  (mouse! "mouseMoved" at 0)
  (mouse! "mousePressed" at 1)
  (settle!))

(define (move! at)
  (mouse! "mouseMoved" at 1)
  (settle!))

(define (up! at)
  (mouse! "mouseReleased" at 0)
  (settle!))

;; A redraw can take the element away between finding and reading it.
(define (ghost)
  (filter values
    (map (lambda (e)
           (test-browser:call (lambda () (guard (c [(not (warning-only? c)) #f]) (element-text e)))))
      (shown ".calendar-event[data-ghost] .calendar-event-time"))))

(define (ghost-column)
  (let ([ghosts (shown ".calendar-event[data-ghost]")])
    (and (pair? ghosts)
         (let ([x (rectangle-x (box (car ghosts)))])
           (exists (lambda (n) (let ([b (box (column n))])
                                 (and (<= (rectangle-x b) x) (< x (+ (rectangle-x b) (rectangle-width b))) n)))
             '(0 1 2 3 4 5 6))))))

(define (waits-for-ghost times)
  (wait-until (lambda () (equal? times (ghost)))))

(define (prompt-text)
  (let ([found (query ".minibuffer-prompt")])
    (if (null? found) "" (text (car found)))))

(define (said)
  (let ([found (query ".echo-area-message")])
    (if (null? found) "" (text (car found)))))

(define (notice)
  (let ([found (query ".calendar-notice-said")])
    (if (null? found) "" (text (car found)))))

(define (point-name)
  (let* ([v (find (lambda (v) (eq? (views:buffer v) (calendar/screen:buffer))) (layout:views))]
         [token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) (document:node-attribute token 'name #f))))

;; The line stands once the command that saved has kept its undo, a moment
;; after the database has the change.
(define (saved!)
  (wait-until (lambda () (not (equal? "" (notice))))))

(define (undo!)
  (press! "C-/")
  (settle!))

;; The top of the hours moves when the line under the bar appears.
(define (grid-top) (rectangle-y (box (car (query ".calendar-column")))))

(test "move by mouse: a ghost follows in quarter hours across days with its times, the old place dashed, and release saves"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 2 (+ (* 13 60) 5)))
  (waits-for-ghost '("12:45–13:45"))
  (check-equal? 1 (length (shown ".calendar-event[data-origin]")))
  (move! (spot 3 (+ (* 14 60) 30)))
  (waits-for-ghost '("14:15–15:15"))
  (check-equal? 3 (ghost-column))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
  (up! (spot 3 (+ (* 14 60) 30)))
  (wait-until (lambda () (equal? '("2027-03-11" 855 915) (when-is "Lunch with Ana"))))
  (check-equal? '() (ghost))
  (check-equal? '() (shown ".calendar-event[data-origin]"))
  (wait-until (lambda () (equal? "Moved Lunch with Ana to Thu 11 Mar, 14:15." (notice))))
  (check-equal? "Lunch with Ana" (point-name)))

(test "undo takes back a move by mouse"
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "move by mouse: a release where the press was moves nothing"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 2 (+ (* 14 60) 45)))
  (waits-for-ghost '("14:30–15:30"))
  (move! (spot 2 (+ (* 12 60) 45)))
  (waits-for-ghost '("12:30–13:30"))
  (up! (spot 2 (+ (* 12 60) 45)))
  (wait-until (lambda () (null? (ghost))))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))

(test "move by mouse: ESC puts it back, and the release after does nothing"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 3 (+ (* 14 60) 30)))
  (waits-for-ghost '("14:15–15:15"))
  (press! "ESC")
  (wait-until (lambda () (null? (ghost))))
  (check-equal? '() (shown ".calendar-event[data-origin]"))
  (move! (spot 4 (* 15 60)))
  (up! (spot 4 (* 15 60)))
  (check-equal? '() (ghost))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))

(test "move by mouse: a redraw during the drag keeps the ghost, and the release saves"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 3 (+ (* 14 60) 30)))
  (waits-for-ghost '("14:15–15:15"))
  (add! "Meanwhile" (at 3 11 9 0) (at 3 11 10 0))
  (wait-until (lambda () (titled ".calendar-event" "Meanwhile")))
  (check-equal? '("14:15–15:15") (ghost))
  (up! (spot 3 (+ (* 14 60) 30)))
  (wait-until (lambda () (equal? '("2027-03-11" 855 915) (when-is "Lunch with Ana"))))
  (saved!)
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana")))))

(test "stretch by mouse: the bottom edge moves the end in quarter hours, never shorter than 15 minutes"
  (down! (spot 4 (+ (* 16 60) 55)))
  (move! (spot 4 (* 18 60)))
  (waits-for-ghost '("16:00–18:00"))
  (up! (spot 4 (* 18 60)))
  (wait-until (lambda () (equal? '("2027-03-12" 960 1080) (when-is "Friday walk"))))
  (wait-until (lambda () (equal? "Friday walk now ends 18:00." (notice))))
  (down! (spot 4 (+ (* 17 60) 55)))
  (move! (spot 4 (* 14 60)))
  (waits-for-ghost '("16:00–16:15"))
  (up! (spot 4 (* 14 60)))
  (wait-until (lambda () (equal? "Friday walk now ends 16:15." (notice))))
  (check-equal? '("2027-03-12" 960 975) (when-is "Friday walk"))
  (undo!)
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-12" 960 1020) (when-is "Friday walk")))))

(test "new by mouse: a drag down empty time grows a block with its times, and release asks the line with the time filled in"
  (down! (spot 3 (* 14 60)))
  (move! (spot 3 (+ (* 14 60) 40)))
  (waits-for-ghost '("14:00–14:45"))
  (move! (spot 3 (+ (* 15 60) 30)))
  (waits-for-ghost '("14:00–15:30"))
  (up! (spot 3 (+ (* 15 60) 30)))
  (wait-until (lambda () (equal? "New event, Thu 11 Mar, 14:00–15:30: " (prompt-text))))
  (check-equal? '("14:00–15:30") (ghost))
  (type! "Review")
  (wait-until (lambda () (equal? "Review" (text (car (shown ".calendar-event[data-ghost] .calendar-event-title"))))))
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-11" 840 930) (when-is "Review"))))
  (saved!)
  (undo!)
  (wait-until (lambda () (not (occurrence "Review")))))

(test "new by mouse: a drag up from where it was pressed, and a line with a time of its own takes it"
  (down! (spot 3 (* 16 60)))
  (move! (spot 3 (+ (* 15 60) 5)))
  (waits-for-ghost '("15:00–16:15"))
  (up! (spot 3 (+ (* 15 60) 5)))
  (wait-until (lambda () (equal? "New event, Thu 11 Mar, 15:00–16:15: " (prompt-text))))
  (type! "Coffee 10am")
  (press! "RET")
  (wait-until (lambda () (equal? '("2027-03-11" 600 660) (when-is "Coffee"))))
  (saved!)
  (undo!)
  (wait-until (lambda () (not (occurrence "Coffee")))))

(test "new by mouse: released off the grid, or dropped with ESC, nothing is made"
  (down! (spot 3 (* 14 60)))
  (move! (spot 3 (* 15 60)))
  (waits-for-ghost '("14:00–15:00"))
  (let ([bar (box (car (query ".calendar-toolbar-title")))])
    (up! (cons (+ (rectangle-x bar) 5) (+ (rectangle-y bar) 5))))
  (wait-until (lambda () (null? (ghost))))
  (check-equal? "" (prompt-text))
  (down! (spot 3 (* 14 60)))
  (move! (spot 3 (* 15 60)))
  (waits-for-ghost '("14:00–15:00"))
  (press! "ESC")
  (wait-until (lambda () (null? (ghost))))
  (up! (spot 3 (* 15 60)))
  (check-equal? "" (prompt-text))
  (down! (spot 3 (* 14 60)))
  (move! (spot 3 (* 15 60)))
  (waits-for-ghost '("14:00–15:00"))
  (up! (spot 3 (* 15 60)))
  (wait-until (lambda () (string=? "New event, Thu 11 Mar, 14:00–15:00: " (prompt-text))))
  (press! "ESC")
  (wait-until (lambda () (null? (ghost))))
  (check-equal? "" (prompt-text)))

(test "new by mouse: a double click on empty time asks the line with an hour from the click"
  (let ([here (spot 4 (+ (* 10 60) 20))])
    (mouse! "mouseMoved" here 0)
    (mouse! "mousePressed" here 1 1)
    (mouse! "mouseReleased" here 0 1)
    (mouse! "mousePressed" here 1 2)
    (mouse! "mouseReleased" here 0 2)
    (wait-until (lambda () (equal? "New event, Fri 12 Mar, 10:15–11:15: " (prompt-text))))
    (check-equal? '("10:15–11:15") (ghost))
    (type! "Call")
    (press! "RET")
    (wait-until (lambda () (equal? '("2027-03-12" 615 675) (when-is "Call"))))
    (saved!)
    (undo!)))

;; The point of the row of whole days over the day N days after Monday.
(define (all-day n)
  (let ([head (box (list-ref (shown ".calendar-dayhead") n))] [slot (box (list-ref (shown ".calendar-slot") n))])
    (cons (+ (rectangle-x head) (/ (rectangle-width head) 2))
          (+ (rectangle-y slot) (rectangle-height slot) -3))))

(test "new by mouse: a drag over days on the row of whole days makes an event of those days"
  (let ([top (grid-top)])
    (down! (all-day 3))
    (move! (all-day 4))
    (wait-until (lambda () (pair? (shown ".calendar-bar[data-ghost]"))))
    (up! (all-day 4))
    (wait-until (lambda () (equal? "New event, Thu 11 Mar – Fri 12 Mar: " (prompt-text))))
    (type! "Trip")
    (press! "RET")
    (wait-until (lambda () (equal? '("2027-03-11" "2027-03-13") (when-is "Trip"))))
    (saved!)
  (undo!)
    (wait-until (lambda () (not (occurrence "Trip"))))))

(test "move by mouse: an all-day bar moves by days, moving no hour, and its end stretches"
  (let ([bar (box (titled ".calendar-bar" "Lisbon"))] [top (grid-top)])
    (down! (cons (+ (rectangle-x bar) 20) (+ (rectangle-y bar) 5)))
    (move! (all-day 1))
    (wait-until (lambda () (pair? (shown ".calendar-bar[data-origin]"))))
    (check-equal? top (grid-top)))
  (up! (all-day 1))
  (wait-until (lambda () (equal? '("2027-03-09" "2027-03-11") (when-is "Lisbon"))))
  (wait-until (lambda () (equal? "Moved Lisbon to Tue 9 Mar – Wed 10 Mar." (notice))))
  (let ([bar (box (titled ".calendar-bar" "Lisbon"))])
    (down! (cons (+ (rectangle-x bar) (rectangle-width bar) -6) (+ (rectangle-y bar) 5))))
  (move! (all-day 4))
  (up! (all-day 4))
  (wait-until (lambda () (equal? "Lisbon now ends Fri 12 Mar." (notice))))
  (check-equal? '("2027-03-09" "2027-03-13") (when-is "Lisbon"))
  (undo!)
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-08" "2027-03-10") (when-is "Lisbon")))))

(test "open an event: a press let go where it was opens its page, and on empty time moves point there"
  (down! (spot 2 (+ (* 12 60) 45)))
  (up! (spot 2 (+ (* 12 60) 45)))
  (wait-until (lambda () (pair? (query ".calendar-page"))))
  (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
  (test-browser:click! page (car (query ".calendar-close button")))
  (wait-until (lambda () (null? (query ".calendar-page"))))
  (down! (spot 4 (* 11 60)))
  (up! (spot 4 (* 11 60)))
  (wait-until (lambda () (equal? "Friday walk" (point-name)))))

(test "move by mouse: a read-only calendar says so and the event stays"
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db "update calendar set writable = 0")
    (press! "g")
    (settle!)
    (down! (spot 2 (+ (* 12 60) 45)))
    (move! (spot 3 (+ (* 14 60) 30)))
    (wait-until (lambda () (equal? "On this computer is read-only" (said))))
    (check-equal? '() (ghost))
    (up! (spot 3 (+ (* 14 60) 30)))
    (check-equal? '("2027-03-10" 750 810) (when-is "Lunch with Ana"))
    (sqlite-execute db "update calendar set writable = 1")
    (sqlite-close db)
    (press! "g")
    (settle!)))

(define (sql! statement)
  (let ([db (sqlite-open (calendar/store:database-path) (sqlite-open-options read-write))])
    (sqlite-execute db statement)
    (sqlite-close db)))

(test "move by mouse: a time changed during the drag asks first, and n leaves it"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 3 (+ (* 14 60) 30)))
  (waits-for-ghost '("14:15–15:15"))
  (sql! "update resource set data = cast(replace(cast(data as text), 'T123000', 'T124500') as blob), revision = revision + 1")
  (up! (spot 3 (+ (* 14 60) 30)))
  (wait-until (lambda () (pair? (query ".minibuffer-question"))))
  (check (equal? "Lunch with Ana changed since. Make your change anyway? (y or n) " (text (car (query ".minibuffer-question")))))
  (press! "n")
  (wait-until (lambda () (null? (ghost))))
  (check-equal? '("2027-03-10" 765 810) (when-is "Lunch with Ana"))
  (sql! "update resource set data = cast(replace(cast(data as text), 'T124500', 'T123000') as blob), revision = revision + 1")
  (press! "g")
  (settle!))

(test "move by mouse: another field changed during the drag is kept beside the new time"
  (down! (spot 2 (+ (* 12 60) 45)))
  (move! (spot 3 (+ (* 14 60) 30)))
  (waits-for-ghost '("14:15–15:15"))
  (sql! "update resource set data = cast(replace(cast(data as text), 'SUMMARY:Lunch with Ana', 'SUMMARY:Lunch with Ben') as blob), revision = revision + 1")
  (up! (spot 3 (+ (* 14 60) 30)))
  (wait-until (lambda () (null? (ghost))))
  (wait-until (lambda () (equal? '("2027-03-11" 855 915) (when-is "Lunch with Ben"))))
  (settle!)
  (press! "C-/")
  (wait-until (lambda () (equal? '("2027-03-10" 750 810) (when-is "Lunch with Ben"))))
  (settle!))

(define (lines) (length (query ".calendar-notice")))

(define (hours-places)
  (map (lambda (e) (rectangle-y (box e))) (shown ".calendar-hour")))

(test "the line said of a change floats over the grid, which it does not move, and is announced"
  (press! "g")
  (settle!)
  (calendar-test/browser:jump! page "22 mar 2027")
  (wait-until (lambda () (equal? "22 – 28 March 2027, week 12" (calendar-test/browser:title page))))
  (add! "Swim" (at 3 24 10 0) (at 3 24 11 0))
  (wait-until (lambda () (titled ".calendar-event" "Swim")))
  (let ([before (hours-places)])
    (down! (spot 2 (+ (* 10 60) 30)))
    (move! (spot 3 (+ (* 10 60) 30)))
    (up! (spot 3 (+ (* 10 60) 30)))
    (wait-until (lambda () (= 1 (lines))))
    (check-equal? before (hours-places))
    (check-equal? "status" (test-browser:call (lambda () (element-attribute (car (query ".calendar-said")) "role"))))
    (undo!)
    (wait-until (lambda () (= 0 (lines))))
    (check-equal? before (hours-places))))

(test "presses pass through the line but for its button: an event under it is dragged"
  (down! (spot 2 (+ (* 10 60) 30)))
  (move! (spot 3 (+ (* 10 60) 30)))
  (up! (spot 3 (+ (* 10 60) 30)))
  (wait-until (lambda () (= 1 (lines))))
  (let* ([words (box (car (query ".calendar-notice-said")))]
         [here (cons (+ (rectangle-x words) 5) (+ (rectangle-y words) 5))]
         [minute (let ([b (box (column 0))]) (* 1440 (/ (- (cdr here) (rectangle-y b)) (rectangle-height b))))])
    ;; A new event under the words, pressed through them.
    (down! here)
    (move! (cons (car here) (- (cdr here) 60)))
    (wait-until (lambda () (pair? (ghost))))
    (press! "ESC")
    (up! here))
  (test-browser:click! page (car (query ".calendar-notice button")))
  (wait-until (lambda () (equal? '("2027-03-24" 600 660) (when-is "Swim")))))

(test "a drag scrolls nothing: not as the ghost comes, and not as it is let go just below the day heads"
  (calendar-test/browser:jump! page "22 mar 2027")
  (press! "C-v")
  (settle!)
  (let* ([before (hours-places)]
         [head (box (car (query ".calendar-top")))]
         [event (box (titled ".calendar-event" "Swim"))]
         [from (cons (+ (rectangle-x event) 20) (+ (rectangle-y event) 10))]
         [below (cons (car from) (+ (rectangle-y head) (rectangle-height head) 16))])
    (down! from)
    (move! (cons (car from) (+ (cdr from) 30)))
    (check-equal? before (hours-places))
    (move! below)
    (up! below)
    (wait-until (lambda () (not (equal? '("2027-03-24" 600 660) (when-is "Swim")))))
    (settle!)
    (check-equal? before (hours-places))
    (undo!)
    (check-equal? before (hours-places)))
  (press! "M-v"))

(add! "Odd" (at 3 30 9 10) (at 3 30 9 40))
(add! "Long" (at 3 30 14 0) (at 3 30 16 0))
(add! "Design" (at 3 31 11 0) (at 3 31 12 0))

(define (week-13!)
  (calendar-test/browser:jump! page "29 mar 2027")
  (wait-until (lambda () (equal? "29 March – 4 April 2027, week 13" (calendar-test/browser:title page))))
  (wait-until (lambda () (titled ".calendar-event" "Design"))))

(test "stretch by mouse: an event of one day keeps to it while the pointer drifts into another column"
  (week-13!)
  (down! (spot 2 (+ (* 11 60) 55)))
  (move! (spot 3 (+ (* 12 60) 30)))
  (waits-for-ghost '("11:00–12:30"))
  (check-equal? 2 (ghost-column))
  (move! (spot 1 (+ (* 13 60) 0)))
  (waits-for-ghost '("11:00–13:00"))
  (up! (spot 1 (+ (* 13 60) 0)))
  (wait-until (lambda () (equal? "Design now ends 13:00." (notice))))
  (check-equal? '("2027-03-31" 660 780) (when-is "Design"))
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-31" 660 720) (when-is "Design")))))

(test "new by mouse: the block keeps to the day it was pressed on while the pointer drifts"
  (down! (spot 3 (* 14 60)))
  (move! (spot 4 (* 15 60)))
  (waits-for-ghost '("14:00–15:00"))
  (check-equal? 3 (ghost-column))
  (press! "ESC")
  (up! (spot 4 (* 15 60)))
  (wait-until (lambda () (null? (ghost)))))

(test "move by mouse: an event moved to another day keeps its minutes"
  (down! (spot 1 (+ (* 9 60) 25)))
  (move! (spot 2 (+ (* 9 60) 25)))
  (waits-for-ghost '("9:10–9:40"))
  (up! (spot 2 (+ (* 9 60) 25)))
  (wait-until (lambda () (equal? '("2027-03-31" 550 580) (when-is "Odd"))))
  (saved!)
  (undo!)
  (wait-until (lambda () (equal? '("2027-03-30" 550 580) (when-is "Odd")))))

;; The ghost is made to answer for the point it is drawn at, to see what is
;; painted over what.
(define (under-ghost-at y)
  (test-browser:call
    (lambda ()
      (let ([result
             (cdp-call (page-session page) "Runtime.evaluate"
               (list (cons "expression"
                       (format "(() => { const find = (r, s) => r.querySelector(s) || [...r.querySelectorAll('*')].reduce((f, e) => f || (e.shadowRoot && find(e.shadowRoot, s)), null); const ghost = find(document, '.calendar-event[data-ghost]'); ghost.style.pointerEvents = 'auto'; const box = ghost.getBoundingClientRect(); if (box.top >= ~a) return 'the ghost stands below'; let r = document; let e = null; for (;;) { const f = r.elementFromPoint(box.left + box.width / 2, ~a); if (!f || f === e) break; e = f; if (!e.shadowRoot) break; r = e.shadowRoot; } ghost.style.pointerEvents = ''; return e.closest('.calendar-top') ? 'the day heads' : e.className; })()"
                         (inexact y) (inexact y)))
                 (cons "returnByValue" #t)))])
        (cdr (assoc "value" (cdr (assoc "result" result))))))))

(test "move by mouse: the ghost passes under the day heads"
  (press! "C-v")
  (settle!)
  (let* ([head (box (car (query ".calendar-top")))]
         [event (box (titled ".calendar-event" "Long"))]
         [from (cons (+ (rectangle-x event) 20) (+ (rectangle-y event) 90))]
         [foot (+ (rectangle-y head) (rectangle-height head))])
    (down! from)
    (move! (cons (car from) (+ foot 8)))
    (wait-until (lambda () (pair? (ghost))))
    (check-equal? "the day heads" (under-ghost-at (- foot 6)))
    (press! "ESC")
    (up! (cons (car from) (+ foot 8))))
  (press! "M-v"))

(test "move by mouse: an event dragged over a count keeps the time under the pointer"
  (do ([i 1 (+ i 1)]) ((> i 12))
    (add! (format "crowd ~a" i) (at 4 1 10 0) (at 4 1 12 0)))
  (wait-until (lambda () (pair? (shown ".calendar-more"))))
  (let* ([more (box (car (shown ".calendar-more")))]
         [from (spot 2 (+ (* 11 60) 20))]
         [to (cons (+ (rectangle-x more) (/ (rectangle-width more) 2)) (cdr from))])
    (down! from)
    (move! to)
    (waits-for-ghost '("11:00–12:00"))
    (up! to))
  (wait-until (lambda () (equal? '("2027-04-01" 660 720) (when-is "Design"))))
  (saved!)
  (undo!))

(test "the line said of a change is out of the way while something is dragged"
  (week-13!)
  (let ([shown? (lambda () (test-browser:call (lambda () (element-style (car (query ".calendar-notice")) "visibility"))))])
    (down! (spot 2 (+ (* 11 60) 20)))
    (move! (spot 3 (+ (* 11 60) 20)))
    (up! (spot 3 (+ (* 11 60) 20)))
    (saved!)
    (check-equal? "visible" (shown?))
    (down! (spot 3 (+ (* 11 60) 20)))
    (move! (spot 4 (+ (* 11 60) 20)))
    (waits-for-ghost '("11:00–12:00"))
    (check-equal? "hidden" (shown?))
    (press! "ESC")
    (up! (spot 4 (+ (* 11 60) 20)))
    (wait-until (lambda () (equal? "visible" (shown?))))
    (undo!)))

;; Views tells no cell over anything in a column but a grid, so every pixel of
;; a box must be its grip's or the column's.
(test "a drag over the borders of an event and of a count keeps the time under the pointer"
  (week-13!)
  (let* ([crowded (box (titled ".calendar-event" "crowd 3"))]
         [more (box (car (shown ".calendar-more")))]
         [own (box (titled ".calendar-event" "Design"))]
         [y (+ (rectangle-y own) 18)]
         ;; On its own colour stripe.
         [from (cons (+ (rectangle-x own) 1) y)])
    (down! from)
    (move! (cons (car from) (+ y 14)))
    (waits-for-ghost '("11:15–12:15"))
    (move! (cons (+ (rectangle-x crowded) 1) y))
    (waits-for-ghost '("11:00–12:00"))
    (check-equal? 3 (ghost-column))
    (move! (cons (+ (rectangle-x more) 1/2) (+ y 14)))
    (waits-for-ghost '("11:15–12:15"))
    (press! "ESC")
    (up! from)
    (wait-until (lambda () (null? (ghost))))))
