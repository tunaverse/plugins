#!tuna
(plugin (dates words))
(import (only (datetime) make-plain-date plain-date-year plain-date-month plain-date-day plain-date-weekday plain-date-add plain-date<? span))

(define %weekdays
  '(("monday" . 1) ("mon" . 1) ("tuesday" . 2) ("tue" . 2) ("tues" . 2) ("wednesday" . 3) ("wed" . 3)
    ("thursday" . 4) ("thu" . 4) ("thur" . 4) ("thurs" . 4) ("friday" . 5) ("fri" . 5) ("saturday" . 6) ("sat" . 6)
    ("sunday" . 7) ("sun" . 7)))

(define %months
  '(("january" . 1) ("jan" . 1) ("february" . 2) ("feb" . 2) ("march" . 3) ("mar" . 3) ("april" . 4) ("apr" . 4)
    ("may" . 5) ("june" . 6) ("jun" . 6) ("july" . 7) ("jul" . 7) ("august" . 8) ("aug" . 8)
    ("september" . 9) ("sep" . 9) ("sept" . 9) ("october" . 10) ("oct" . 10) ("november" . 11) ("nov" . 11)
    ("december" . 12) ("dec" . 12)))

(define %weekday-names '#("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))
(define %month-names '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (weekday number) "Returns the name of the weekday NUMBER, 1 for Monday." (vector-ref %weekday-names (- number 1)))
(define (month date) "Returns the name of the month of DATE." (vector-ref %month-names (- (plain-date-month date) 1)))

(define (write-date date)
  "Returns DATE as Wed 30 Dec 2026, which read-date reads."
  (format "~a ~a ~a ~a" (substring (weekday (plain-date-weekday date)) 0 3) (plain-date-day date) (substring (month date) 0 3) (plain-date-year date)))

(define (write-day date)
  "Returns DATE as Wednesday 30 December 2026."
  (format "~a ~a ~a ~a" (weekday (plain-date-weekday date)) (plain-date-day date) (month date) (plain-date-year date)))

(define (%plain word)
  (let loop ([n (string-length word)])
    (if (and (> n 1) (memv (string-ref word (- n 1)) '(#\, #\. #\;)))
        (loop (- n 1))
        (string-downcase (substring word 0 n)))))

(define (%words text)
  (let loop ([chars (string->list text)] [word '()] [words '()])
    (let ([ended (if (null? word) words (cons (%plain (list->string (reverse word))) words))])
      (cond
        [(null? chars) (reverse ended)]
        [(char-whitespace? (car chars)) (loop (cdr chars) '() ended)]
        [else (loop (cdr chars) (cons (car chars) word) words)]))))

(define (%number text least most)
  (and (<= 1 (string-length text) 4)
       (for-all (lambda (c) (char<=? #\0 c #\9)) (string->list text))
       (let ([n (string->number text)]) (and (<= least n most) n))))

(define (%valid-date year month day)
  (guard (c [(assertion-violation? c) #f]) (make-plain-date year month day)))

;; A day and month with no year is the next one from today.
(define (%next-date today month day)
  (let loop ([year (plain-date-year today)])
    (and (< year (+ 9 (plain-date-year today)))
         (let ([date (%valid-date year month day)])
           (if (and date (not (plain-date<? date today))) date (loop (+ year 1)))))))

(define (%iso text)
  (and (= (string-length text) 10) (char=? (string-ref text 4) #\-) (char=? (string-ref text 7) #\-)
       (let ([y (%number (substring text 0 4) 1 9998)] [m (%number (substring text 5 7) 1 12)]
             [d (%number (substring text 8 10) 1 31)])
         (and y m d (%valid-date y m d)))))

(define (%later today n unit)
  (plain-date-add today
    (case unit
      [(#\d) (span [days n])]
      [(#\w) (span [weeks n])]
      [(#\m) (span [months n])]
      [else (span [years n])])))

(define (%day text)
  (let ([n (string-length text)])
    (or (%number text 1 31)
        (and (> n 2) (member (substring text (- n 2) n) '("st" "nd" "rd" "th")) (%number (substring text 0 (- n 2)) 1 31)))))

(define (%ahead text today)
  "Returns the date that TEXT, as +3, +2w or +1m, counts from TODAY, or #f."
  (let ([n (string-length text)])
    (and (> n 1) (char=? #\+ (string-ref text 0))
         (let* ([unit (string-ref text (- n 1))] [unit? (memv unit '(#\d #\w #\m #\y))]
                [count (%number (substring text 1 (if unit? (- n 1) n)) 0 999)])
           (and count (%later today count (if unit? unit #\d)))))))

(define (%named table word) (cond [(assoc word table) => cdr] [else #f]))

(define (%weekday-from today number least)
  (let ([ahead (mod (- number (plain-date-weekday today)) 7)])
    (%later today (if (< ahead least) (+ ahead 7) ahead) #\d)))

;; The next day of the month with that number, in a month that has it.
(define (%day-from today number)
  (let loop ([first (make-plain-date (plain-date-year today) (plain-date-month today) 1)])
    (let ([date (%valid-date (plain-date-year first) (plain-date-month first) number)])
      (if (and date (not (plain-date<? date today))) date (loop (%later first 1 #\m))))))

(define (read-date text today)
  "Returns the plain date that TEXT names, TODAY being today, or #f: today, tomorrow, fri, next fri, next week, 12, 12 jan, jan 12 2027, 2027-01-12, +3 for three days ahead, +2w or +1m. A weekday may stand before a day and a month."
  (let read ([words (%words text)])
    (define (dated day month year)
      (and day month (if year (%valid-date year month day) (%next-date today month day))))
    (define (year-of rest) (and (pair? rest) (null? (cdr rest)) (%number (car rest) 1900 9998)))
    (cond
      [(null? words) #f]
      [(null? (cdr words))
       (let ([w (car words)])
         (cond
           [(string=? w "today") today]
           [(string=? w "tomorrow") (%later today 1 #\d)]
           [(%named %weekdays w) => (lambda (n) (%weekday-from today n 0))]
           [(%day w) => (lambda (n) (%day-from today n))]
           [else (or (%iso w) (%ahead w today))]))]
      [(and (string=? (car words) "next") (null? (cddr words)))
       (cond
         [(%named %weekdays (cadr words)) => (lambda (n) (%weekday-from today n 1))]
         [(assoc (cadr words) '(("week" . #\w) ("month" . #\m) ("year" . #\y))) => (lambda (u) (%later today 1 (cdr u)))]
         [else #f])]
      [(%named %weekdays (car words)) (and (pair? (cddr words)) (not (%named %weekdays (cadr words))) (read (cdr words)))]
      [else
       (let ([year (year-of (cddr words))])
         (and (or year (null? (cddr words)))
              (or (dated (%day (car words)) (%named %months (cadr words)) year)
                  (dated (%day (cadr words)) (%named %months (car words)) year))))])))

;;; Times, in minutes from the start of the day

;; "3 PM" as "3" and pm, "9.30" as "9:30" and #f.
(define (%halved text)
  (let* ([s (list->string (map (lambda (c) (if (char=? c #\.) #\: c)) (remp char-whitespace? (string->list (string-downcase text)))))]
         [n (string-length s)])
    (define (ends? end) (let ([m (string-length end)]) (and (> n m) (string=? end (substring s (- n m) n)))))
    (cond
      [(string=? s "noon") (values "12:00" #f)]
      [(string=? s "midnight") (values "0:00" #f)]
      [(or (ends? "am") (ends? "pm")) (values (substring s 0 (- n 2)) (if (ends? "am") 'am 'pm))]
      [(or (ends? "a") (ends? "p")) (values (substring s 0 (- n 1)) (if (ends? "a") 'am 'pm))]
      [else (values s #f)])))

(define (%clock-parts s)
  (let ([n (string-length s)])
    (let loop ([i 0])
      (cond
        [(= i n) (if (<= n 2) (values s #f) (values (substring s 0 (- n 2)) (substring s (- n 2) n)))]
        [(char=? #\: (string-ref s i)) (values (substring s 0 i) (substring s (+ i 1) n))]
        [else (loop (+ i 1))]))))

(define (%read-parts text clock)
  "Returns the time TEXT writes or #f, whether it writes the minutes, and the half of the day it writes or #f."
  (let*-values ([(s half) (%halved text)] [(hours minutes) (%clock-parts s)])
    (let ([h (and (<= (string-length hours) 2) (%number hours (if half 1 0) (if half 12 23)))]
          [m (if minutes (and (= 2 (string-length minutes)) (%number minutes 0 59)) 0)])
      (values
        (and h m
             (+ m (* 60 (case half
                          [(am) (mod h 12)]
                          [(pm) (+ 12 (mod h 12))]
                          ;; With the 12-hour clock 3 is in the afternoon; 03
                          ;; is written as the 24-hour clock writes it.
                          [else (if (and (eqv? clock 12) (<= 1 h 7) (= 1 (string-length hours))) (+ h 12) h)]))))
        (and minutes #t) half))))

(define (read-time text clock)
  "Returns the time of day that TEXT names, as 15:30, 3pm, 3p, 9, 0930 or noon, in minutes from the start of the day, or #f. By a CLOCK of 12 hours a lone 1 to 7 is in the afternoon."
  (let-values ([(minute minutes? half) (%read-parts text clock)]) minute))

(define (write-time minute clock)
  "Returns the time MINUTE minutes from the start of the day as 15:30, or by a CLOCK of 12 hours as 3:30 pm."
  (let ([h (div minute 60)] [m (mod minute 60)])
    (if (eqv? clock 12)
        (format "~d:~2,'0d ~a" (if (= 0 (mod h 12)) 12 (mod h 12)) m (if (< h 12) "am" "pm"))
        (format "~d:~2,'0d" h m))))

(define (%without-repeats l)
  (let loop ([l l] [kept '()]) (cond [(null? l) (reverse kept)] [(memv (car l) kept) (loop (cdr l) kept)] [else (loop (cdr l) (cons (car l) kept))])))

(define (%round-the-clock from)
  (%without-repeats (cons from (map (lambda (i) (mod (* 30 (+ 1 (div from 30) i)) 1440)) (iota 48)))))

(define (%starts? part s) (and (<= (string-length part) (string-length s)) (string=? part (substring s 0 (string-length part)))))

(define (times text clock now)
  "Returns the times to offer for TEXT, typed as a time by a CLOCK of 12 or 24 hours, the likeliest first. For no text, or a time written to the minute, they go round the clock by half hours, from NOW or that time."
  (if (for-all char-whitespace? (string->list text))
      (%round-the-clock now)
      (let-values ([(minute minutes? half) (%read-parts text clock)])
        (if (and minute minutes?)
            (%round-the-clock minute)
            (let*-values ([(plain ignored) (%halved text)]
                          [(quarters) (lambda (from) (map (lambda (i) (+ from (* 15 i))) (iota 4)))]
                          [(step) (if minute 60 15)]
                          [(begun) (filter (lambda (t) (%starts? plain (write-time t clock))) (map (lambda (i) (* step i)) (iota (div 1440 step))))])
              (%without-repeats
                (append
                  (cond
                    [(not minute) '()]
                    [half (quarters minute)]
                    [else (append (quarters minute) (quarters (mod (+ minute 720) 1440)))])
                  (if half (filter (lambda (t) (eq? (< t 720) (eq? half 'am))) begun) begun))))))))
