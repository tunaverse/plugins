#!tuna
(plugin (automations times))
(import (only (datetime) make-instant make-plain-date instant-seconds instant->zoned-date-time zoned-date-time->plain-date zoned-date-time-instant
          make-plain-date-time plain-date-time->zoned-date-time plain-date-add plain-date-weekday plain-date-year
          plain-date-month plain-date-day span))

(define forms "weekdays 9:00, daily 9:00, mon,thu 14:30, every 30 minutes, in 30 minutes, tomorrow 9:00 or 2027-01-12 9:00")

(define %day-names '(("mon" . 1) ("tue" . 2) ("wed" . 3) ("thu" . 4) ("fri" . 5) ("sat" . 6) ("sun" . 7)))

(define %largest-count 100000)

(define (%words text separator?)
  (let loop ([i (fx- (string-length text) 1)] [word '()] [words '()])
    (cond
      [(fx< i 0) (if (null? word) words (cons (list->string word) words))]
      [(separator? (string-ref text i))
       (loop (fx- i 1) '() (if (null? word) words (cons (list->string word) words)))]
      [else (loop (fx- i 1) (cons (char-downcase (string-ref text i)) word) words)])))

(define (%digits word most)
  (and (fx<= 1 (string-length word) most)
       (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list word))
       (string->number word)))

;; "9:00" as (9 0), else #f.
(define (%clock-time word)
  (let ([parts (%words word (lambda (c) (char=? c #\:)))])
    (and (fx= (length parts) 2)
         (fx= (string-length (cadr parts)) 2)
         (let ([hour (%digits (car parts) 2)] [minute (%digits (cadr parts) 2)])
           (and hour minute (fx< hour 24) (fx< minute 60)
                (fx= (string-length word) (fx+ (string-length (car parts)) 3))
                (list hour minute))))))

(define (%duration count unit)
  (let ([n (%digits count 6)] [size (cond [(member unit '("minute" "minutes")) 60] [(member unit '("hour" "hours")) 3600] [else #f])])
    (and n size (<= 1 n %largest-count) (* n size))))

(define (%days word)
  (cond
    [(string=? word "daily") '(1 2 3 4 5 6 7)]
    [(string=? word "weekdays") '(1 2 3 4 5)]
    [else
     (let ([days (map (lambda (name) (cond [(assoc name %day-names) => cdr] [else #f]))
                      (%words word (lambda (c) (char=? c #\,))))])
       (and (pair? days) (for-all values days) (list-sort < days)))]))

;; "2027-01-12" as (2027 1 12), else #f.
(define (%calendar-date word)
  (and (fx= (string-length word) 10) (char=? #\- (string-ref word 4)) (char=? #\- (string-ref word 7))
       (let ([year (%digits (substring word 0 4) 4)] [month (%digits (substring word 5 7) 2)] [day (%digits (substring word 8 10) 2)])
         (and year month day (fx< 0 year 9999)
              (guard (c [(assertion-violation? c) #f]) (make-plain-date year month day) (list year month day))))))

(define (parse text)
  "Returns the schedule that TEXT, one of automations/times:forms, names, as data, or #f."
  (let ([words (%words text char-whitespace?)])
    (cond
      [(fx= (length words) 2)
       (let ([first (car words)] [at (%clock-time (cadr words))])
         (and at
              (cond
                [(string=? first "tomorrow") (cons 'tomorrow at)]
                [(%calendar-date first) => (lambda (date) (cons* 'on date at))]
                [(%days first) => (lambda (days) (cons* 'days days at))]
                [else #f])))]
      [(and (fx= (length words) 3) (member (car words) '("every" "in")))
       (let ([seconds (%duration (cadr words) (caddr words))])
         (and seconds (list (string->symbol (car words)) seconds)))]
      [else #f])))

(define (%date seconds zone)
  (zoned-date-time->plain-date (instant->zoned-date-time (make-instant seconds 0) zone)))

;; A time the clocks skip moves past the gap, and one they repeat is its
;; first occurrence, so each date gives one moment.
(define (%moment date hour minute zone)
  (instant-seconds
    (zoned-date-time-instant
      (plain-date-time->zoned-date-time
        (make-plain-date-time (plain-date-year date) (plain-date-month date) (plain-date-day date) hour minute)
        zone))))

(define (%next-day date) (plain-date-add date (span [days 1])))

(define (%next-on-days days hour minute after zone)
  (let loop ([date (%date after zone)])
    (let ([at (and (memv (plain-date-weekday date) days) (%moment date hour minute zone))])
      (if (and at (> at after)) at (loop (%next-day date))))))

(define (first-time schedule now zone)
  "Returns the first time, in seconds since 1970, at which SCHEDULE made at NOW is due in ZONE."
  (case (car schedule)
    [(days) (%next-on-days (cadr schedule) (caddr schedule) (cadddr schedule) now zone)]
    [(every in) (+ now (cadr schedule))]
    [(tomorrow) (%moment (%next-day (%date now zone)) (cadr schedule) (caddr schedule) zone)]
    [(on) (%moment (apply make-plain-date (cadr schedule)) (caddr schedule) (cadddr schedule) zone)]))

(define (following-time schedule due now zone)
  "Returns the first time after NOW at which SCHEDULE, last due at DUE, is due again, or #f when it runs once."
  (case (car schedule)
    [(days) (%next-on-days (cadr schedule) (caddr schedule) (cadddr schedule) (max due now) zone)]
    [(every) (let ([period (cadr schedule)]) (+ due (* period (+ 1 (quotient (max 0 (- now due)) period)))))]
    [(in tomorrow on) #f]))

(define (latest-time schedule due now zone)
  "Returns the last time, from DUE on, at which SCHEDULE is due and that is not after NOW."
  (case (car schedule)
    [(every) (let ([period (cadr schedule)]) (+ due (* period (quotient (max 0 (- now due)) period))))]
    [(days)
     (let loop ([due due])
       (let ([next (following-time schedule due due zone)])
         (if (<= next now) (loop next) due)))]
    [(in tomorrow on) due]))
