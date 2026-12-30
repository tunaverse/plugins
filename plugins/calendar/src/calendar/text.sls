#!tuna
(plugin (calendar text))
(import (calendar words) (options)
        (only (datetime) plain-date-year plain-date-month plain-date-day plain-date-weekday plain-date-week-of-year plain-date=?
              plain-date-add plain-date-until span span-days zoned-date-time->plain-date zoned-date-time-instant zoned-date-time-time-zone instant->zoned-date-time instant-seconds))

(define %weekdays '(monday tuesday wednesday thursday friday saturday sunday))

(options:define-option clock 24 (lambda (v) (memv v '(12 24)))
  "Whether times read 15:00 (24) or 3pm (12).")

(options:define-option week-start 'monday (lambda (v) (and (memq v %weekdays) #t))
  "The day a week starts on, such as monday or sunday.")

(define %weekday-names '#("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(define %month-names
  '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (weekday date) "Returns the name of the weekday of DATE." (vector-ref %weekday-names (- (plain-date-weekday date) 1)))
(define (short-weekday date) "Returns the weekday of DATE in three letters." (substring (weekday date) 0 3))
(define (month date) "Returns the name of the month of DATE." (vector-ref %month-names (- (plain-date-month date) 1)))
(define (%short-month date) (substring (month date) 0 3))

(define (%pad m) (if (< m 10) (string-append "0" (number->string m)) (number->string m)))

(define (%hour12 h) (let ([h (mod h 12)]) (if (= h 0) 12 h)))

(define (%half minute) (if (< (mod minute 1440) 720) "am" "pm"))

(define (%bare minute)
  (let* ([minute (mod minute 1440)] [m (mod minute 60)] [h (%hour12 (div minute 60))])
    (if (= m 0) (number->string h) (string-append (number->string h) ":" (%pad m)))))

(define (time minute)
  "Returns the minute of a day MINUTE as a time, 9:00 or 9am."
  (if (eqv? (clock) 12)
      (string-append (%bare minute) (%half minute))
      (let ([minute (mod minute 1440)]) (string-append (number->string (div minute 60)) ":" (%pad (mod minute 60))))))

(define (range start end)
  "Returns the times from the minute START to the minute END, as 9:00–10:15 or 9–10:15am."
  (cond
    [(not (eqv? (clock) 12)) (string-append (time start) "–" (time end))]
    [(string=? (%half start) (%half end)) (string-append (%bare start) "–" (time end))]
    [else (string-append (time start) "–" (time end))]))

(define (duration minutes)
  "Returns MINUTES as a length, such as 45 min or 1 h 30."
  (cond
    [(< minutes 60) (format "~a min" minutes)]
    [(= 0 (mod minutes 60)) (format "~a h" (div minutes 60))]
    [else (format "~a h ~a" (div minutes 60) (mod minutes 60))]))

(define (day date)
  "Returns DATE as Wednesday 30 December."
  (format "~a ~a ~a" (weekday date) (plain-date-day date) (month date)))

(define (day-with-year date)
  "Returns DATE as Wednesday 30 December 2026."
  (format "~a ~a" (day date) (plain-date-year date)))

(define (short-day date)
  "Returns DATE as Wed 30 Dec."
  (format "~a ~a ~a" (short-weekday date) (plain-date-day date) (%short-month date)))

(define (%days n) (span [days n]))

(define (week-first date)
  "Returns the first day of the week that holds DATE."
  (let ([start (- (length %weekdays) (length (memq (week-start) %weekdays)))])
    (plain-date-add date (%days (- (mod (- (- (plain-date-weekday date) 1) start) 7))))))

(define (week-number first)
  "Returns the ISO week of the Thursday of the week that starts on FIRST."
  (plain-date-week-of-year (plain-date-add first (%days (mod (- 4 (plain-date-weekday first)) 7)))))

(define (%span-of first last full?)
  (let* ([month-name (if full? month %short-month)]
         [date (lambda (d year?)
                 (if year?
                     (format "~a ~a ~a" (plain-date-day d) (month-name d) (plain-date-year d))
                     (format "~a ~a" (plain-date-day d) (month-name d))))])
    (cond
      [(not (= (plain-date-year first) (plain-date-year last))) (string-append (date first #t) " – " (date last #t))]
      [(= (plain-date-month first) (plain-date-month last))
       (format "~a – ~a" (plain-date-day first) (date last #t))]
      [else (string-append (date first #f) " – " (date last #t))])))

(define (week-title first)
  "Returns the title of the week that starts on FIRST, its ISO week with it."
  (format "~a, week ~a" (%span-of first (plain-date-add first (%days 6)) #t) (week-number first)))

(define (days-title first last)
  "Returns the title of the days from FIRST to LAST, with short months."
  (%span-of first last #f))

(define (%ahead minutes)
  (if (and (> minutes 60) (> (mod minutes 60) 0))
      (string-append (duration minutes) " min")
      (duration minutes)))

(define (relative start end now)
  "Returns how the event from START to END, zoned date-times, stands to the instant NOW: in 1 h 48 min, now, 42 min left, or #f once it has ended."
  (let ([until (div (- (instant-seconds (zoned-date-time-instant start)) (instant-seconds now)) 60)]
        [left (div (- (instant-seconds (zoned-date-time-instant end)) (instant-seconds now)) 60)])
    (cond
      [(> until (* 24 60))
       (let ([days (span-days (plain-date-until
                                (zoned-date-time->plain-date (instant->zoned-date-time now (zoned-date-time-time-zone start)))
                                (zoned-date-time->plain-date start)))])
         (if (= days 1) "tomorrow" (format "in ~a days" days)))]
      [(> until 0) (string-append "in " (%ahead until))]
      [(> left 0) (format "now, ~a left" (%ahead left))]
      [else #f])))

(define (city zone-name)
  "Returns the place the time zone ZONE-NAME is named for, as New York."
  (let* ([from (let loop ([i (- (string-length zone-name) 1)])
                 (cond [(< i 0) 0] [(char=? (string-ref zone-name i) #\/) (+ i 1)] [else (loop (- i 1))]))])
    (list->string (map (lambda (c) (if (char=? c #\_) #\space c))
                    (string->list (substring zone-name from (string-length zone-name)))))))


;;; Repeats and whens, as a page says them and as a form writes them

(define (%and words)
  (cond
    [(null? (cdr words)) (car words)]
    [(null? (cddr words)) (string-append (car words) " and " (cadr words))]
    [else (string-append (car words) ", " (%and (cdr words)))]))

(define (%suffix n)
  (cond
    [(memv (mod n 100) '(11 12 13)) "th"]
    [(= 1 (mod n 10)) "st"]
    [(= 2 (mod n 10)) "nd"]
    [(= 3 (mod n 10)) "rd"]
    [else "th"]))

(define (%ordinal n) (string-append (number->string n) (%suffix n)))

(define (%nth n)
  (case n [(1) "first"] [(2) "second"] [(3) "third"] [(4) "fourth"] [(5) "fifth"] [else "last"]))

(define %units '((daily . "day") (weekly . "week") (monthly . "month") (yearly . "year")))

(define (%every repeat weekday-name)
  (let* ([frequency (calendar/words:repeat-frequency repeat)]
         [interval (calendar/words:repeat-interval repeat)]
         [days (list-sort (lambda (a b) (< (cdr a) (cdr b))) (calendar/words:repeat-days repeat))]
         [month-days (calendar/words:repeat-month-days repeat)]
         [unit (cdr (assq frequency %units))])
    (cond
      [(and (eq? frequency 'weekly) (= interval 1) (equal? (map cdr days) '(1 2 3 4 5))) "every weekday"]
      [else
       (string-append
         (if (= interval 1) (string-append "every " unit) (format "every ~a ~as" interval unit))
         (cond
           [(and (eq? frequency 'weekly) (pair? days))
            (string-append " on " (%and (map (lambda (d) (weekday-name (cdr d))) days)))]
           [(and (eq? frequency 'monthly) (pair? days))
            (format " on the ~a ~a" (%nth (car (car (calendar/words:repeat-days repeat))))
              (weekday-name (cdr (car (calendar/words:repeat-days repeat)))))]
           [(equal? month-days '(-1)) " on the last day"]
           [(pair? month-days) (string-append " on the " (%and (map %ordinal month-days)))]
           [else ""]))])))

(define (repeat repeat year)
  "Returns what REPEAT, a repeat of calendar/words or never or #f, says, as every 2 weeks on Wednesday until 30 June, leaving out an end's YEAR."
  (cond
    [(not repeat) "by a rule Tuna cannot edit"]
    [(eq? repeat 'never) "never"]
    [else
     (let ([until (calendar/words:repeat-until repeat)] [count (calendar/words:repeat-count repeat)])
       (string-append
         (%every repeat (lambda (d) (vector-ref %weekday-names (- d 1))))
         (if until
             (format " until ~a ~a~a" (plain-date-day until) (month until)
               (if (= year (plain-date-year until)) "" (format " ~a" (plain-date-year until))))
             "")
         (if count (format ", ~a time~a" count (if (= count 1) "" "s")) "")))]))

(define (%lower-day date)
  (string-downcase (format "~a ~a ~a ~a" (short-weekday date) (plain-date-day date) (%short-month date) (plain-date-year date))))

(define (%lower-date date)
  (string-downcase (format "~a ~a ~a" (plain-date-day date) (%short-month date) (plain-date-year date))))

(define (%short-weekday-named d)
  (string-downcase (substring (vector-ref %weekday-names (- d 1)) 0 3)))

(define (repeat-field repeat)
  "Returns REPEAT, a repeat of calendar/words or never or #f, as a form's Repeat line writes it, which calendar/words:read-repeat reads back."
  (cond
    [(not repeat) "by a rule Tuna cannot edit"]
    [(eq? repeat 'never) "never"]
    [else
     (let ([until (calendar/words:repeat-until repeat)] [count (calendar/words:repeat-count repeat)])
       (string-append
         (%every repeat %short-weekday-named)
         (if until (string-append " until " (%lower-date until)) "")
         (if count (format ", ~a time~a" count (if (= count 1) "" "s")) "")))]))

(define (when-field first last start end)
  "Returns a form's When line for an event from the date FIRST to LAST, its START and END minutes from the start of FIRST, or #f for whole days, which calendar/words:read-when reads back."
  (cond
    [(not start)
     (cond
       [(plain-date=? first last) (%lower-day first)]
       [(and (= (plain-date-year first) (plain-date-year last)) (= (plain-date-month first) (plain-date-month last)))
        (string-downcase (format "~a-~a ~a ~a" (plain-date-day first) (plain-date-day last) (%short-month first) (plain-date-year first)))]
       [else (string-append (%lower-date first) " - " (%lower-date last))])]
    [(= start end) (string-append (%lower-day first) " " (time start))]
    [(< (- end start) 1440) (string-append (%lower-day first) " " (time start) "-" (time end))]
    [else
     (string-append (%lower-day first) " " (time start) " - " (%lower-day (plain-date-add first (%days (div end 1440))))
       " " (time end))]))
