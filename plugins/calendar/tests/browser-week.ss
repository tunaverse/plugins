#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp page) (calendar) (calendar store) (calendar screen)
        (calendar-test events)
        (buffers) (document) (views) (layout) (keys) (flash) (commands) (command-picker) (completion) (minibuffer) (codicons) (design-tokens))

(putenv "TZ" "Europe/London")

(define add! calendar-test/events:add!)
(define (at month d hour minute) (calendar-test/events:at month d hour minute))
(define (day month d) (calendar-test/events:day month d))

(add! "Standup" (at 3 10 9 0) (at 3 10 9 15))
(add! "Lunch with Ana" (at 3 10 12 30) (at 3 10 13 30))
(add! "Ana in Lisbon" (day 3 8) (day 3 11))
(add! "Brunch" (at 3 13 11 0) (at 3 13 13 0))
(add! "Coffee with Dee" (at 3 10 15 0) (at 3 10 15 45))
(add! "Night train" (at 3 9 0 0) (at 3 9 0 30))

(define (open width height)
  (test-browser:open (page-options [width width] [height height] [color-scheme (color-scheme light)])))

(define (query page selector) (test-browser:call (lambda () (page-query page selector))))

(define (style element name) (test-browser:call (lambda () (element-style element name))))

(define (text element) (test-browser:call (lambda () (element-text element))))

(define (box element) (test-browser:call (lambda () (element-box element))))

;; An element in a hidden column has no box. The guard is inside the call,
;; whose thread would report the raise.
(define (shown page selector)
  (filter (lambda (e) (test-browser:call (lambda () (guard (c [(not (warning-only? c)) #f]) (element-box e) #t))))
    (query page selector)))

(define (shown-texts page selector) (map text (shown page selector)))

(define (press! page keys) (test-browser:press! page keys))

(define (wait-until thunk) (test-runner:wait-until thunk))

(define (open-calendar! page)
  (press! page "M-x")
  (test-browser:type! page "calendar:calendar")
  (press! page "RET")
  (wait-until (lambda () (pair? (query page ".calendar-week")))))

(define (jump! page date)
  (press! page "j")
  (test-browser:type! page date)
  (press! page "RET"))

(define (heads page) (shown-texts page ".calendar-dayhead"))

(define (title page)
  (apply string-append (shown-texts page ".calendar-toolbar-title > span")))

(define (inside-width? page selector width)
  (for-all (lambda (e) (let ([b (box e)]) (<= (+ (rectangle-x b) (rectangle-width b)) (+ width 1/2))))
    (shown page selector)))

(define wide (open 1600 1000))

(open-calendar! wide)
(jump! wide "10 mar 2027")
(wait-until (lambda () (equal? "8 – 14 March 2027, week 10" (title wide))))

(test "a wide view shows seven days and the whole title, nothing past its edge"
  (check-equal? 7 (length (heads wide)))
  (check (inside-width? wide ".calendar-toolbar button, .calendar-dayhead, .calendar-column, .calendar-bar" 1600)))

(test "an event of 45 minutes keeps its time line when point is elsewhere"
  (check (pair? (query wide ".calendar-event[title=\"Coffee with Dee\"]")))
  (check-equal? '("15:00–15:45") (shown-texts wide ".node:not(.at-cursor) > .calendar-event[title=\"Coffee with Dee\"] .calendar-event-time")))

(test "scroll the hours: C-v and M-v move the hours, the day heads and all-day events staying"
  ;; The page opens scrolled to the hour it is now; point on an event at
  ;; midnight scrolls to the top, which the scrolling below starts from.
  (jump! wide "9 mar 2027")
  (let ([head (box (car (query wide ".calendar-top")))]
        [hour (rectangle-y (box (car (query wide ".calendar-hour"))))])
    (press! wide "C-v")
    (wait-until (lambda () (< (rectangle-y (box (car (query wide ".calendar-hour")))) hour)))
    (check-equal? (rectangle-y head) (rectangle-y (box (car (query wide ".calendar-top")))))
    (press! wide "M-v")
    (wait-until (lambda () (= (rectangle-y (box (car (query wide ".calendar-hour")))) hour)))))

(test "a point moved above what is shown comes below the day heads, not under them"
  (press! wide "C-v")
  (press! wide "f")
  (wait-until (lambda () (equal? "15 – 21 March 2027, week 11" (title wide))))
  (wait-until (lambda () (pair? (query wide ".node.at-cursor > .calendar-daymark"))))
  (wait-until
    (lambda ()
      (let ([mark (box (car (query wide ".node.at-cursor > .calendar-daymark")))]
            [head (box (car (query wide ".calendar-top")))])
        (>= (rectangle-y mark) (+ (rectangle-y head) (rectangle-height head))))))
  (press! wide "b"))

(define (point-name)
  (let* ([v (find (lambda (v) (eq? (views:buffer v) (calendar/screen:buffer))) (layout:views))]
         [token (document:token (buffers:document (views:buffer v)) (views:point v))])
    (and (document:node? token) (document:node-attribute token 'name #f))))

(test "search and flash find events by their words, and leave point on the one chosen"
  (jump! wide "10 mar 2027")
  (wait-until (lambda () (equal? "Standup" (point-name))))
  (press! wide "C-s")
  (test-browser:type! wide "lunch")
  (press! wide "RET")
  (wait-until (lambda () (equal? "Lunch with Ana" (point-name))))
  (jump! wide "10 mar 2027")
  (wait-until (lambda () (equal? "Standup" (point-name))))
  (keys:bind! keys:global "C-;" flash:jump)
  (press! wide "C-;")
  (test-browser:type! wide "lun")
  (wait-until (lambda () (pair? (query wide "[data-flash-label]"))))
  (press! wide "RET")
  (wait-until (lambda () (equal? "Lunch with Ana" (point-name)))))

(define medium (open 1000 700))

(test "a view 1000 wide shows the week with nothing past its edge"
  (test-browser:wait-for-applied medium)
  (check-equal? 7 (length (heads medium)))
  (check (inside-width? medium ".calendar-toolbar button, .calendar-dayhead, .calendar-column, .calendar-bar" 1000)))

(define narrow (open 390 844))

(test "a narrow view shows three days from the date at point, and f steps by three"
  (jump! narrow "10 mar 2027")
  (wait-until (lambda () (equal? "10 – 12 Mar 2027" (title narrow))))
  (check-equal? '("Wed10" "Thu11" "Fri12") (heads narrow))
  (check (inside-width? narrow ".calendar-toolbar button, .calendar-column, .calendar-bar, .calendar-event" 390))
  (press! narrow "f")
  (wait-until (lambda () (equal? "13 – 15 Mar 2027" (title narrow))))
  (check-equal? '("Sat13" "Sun14" "Mon15") (heads narrow))
  (press! narrow "b")
  (wait-until (lambda () (equal? "10 – 12 Mar 2027" (title narrow)))))

(test "a narrow view without today shows no now line or its label"
  (check-equal? '() (shown narrow ".calendar-now-label"))
  (check-equal? '() (shown narrow ".calendar-now")))

(test "a narrow view shows an event's page in the calendar's place"
  (jump! narrow "10 mar 2027")
  (press! narrow "RET")
  (wait-until (lambda () (pair? (query narrow ".calendar-page"))))
  (check-equal? '() (query narrow ".calendar-week"))
  (press! narrow "q")
  (wait-until (lambda () (pair? (query narrow ".calendar-week")))))
