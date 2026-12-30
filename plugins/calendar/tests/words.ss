#!tuna
(import (tuna) (test) (calendar words) (only (datetime) make-plain-date plain-date->iso8601))

;; Wednesday 30 December 2026, 10:42.
(define today (make-plain-date 2026 12 30))
(define now (+ (* 10 60) 42))
(define point (make-plain-date 2027 3 3))

(define (hm h m) (+ (* 60 h) m))

(define (read text clock)
  (read-over text point #f clock))

(define (read-over text last times clock)
  (let ([line (calendar/words:read-line text today now point last times clock 60 '("Home" "Work"))])
    (list (calendar/words:line-title line)
      (plain-date->iso8601 (calendar/words:line-first line))
      (plain-date->iso8601 (calendar/words:line-last line))
      (calendar/words:line-start line)
      (calendar/words:line-end line)
      (calendar/words:line-place line)
      (calendar/words:line-calendar line))))

(define (check-lines clock table)
  (for-each (lambda (row) (check-equal? (cdr row) (read (car row) clock))) table))

(test "a line reads its title, date, times, place and calendar, and keeps the rest in the title"
  (check-lines 24
    `(("coffee with Dee fri 3pm for 45m at Rivoli /home"
       "coffee with Dee" "2027-01-01" "2027-01-01" ,(hm 15 0) ,(hm 15 45) "Rivoli" "Home")
      ("coffee fri 15:00" "coffee" "2027-01-01" "2027-01-01" ,(hm 15 0) ,(hm 16 0) "" #f)
      ("Lunch" "Lunch" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Lunch 12:30" "Lunch" "2027-03-03" "2027-03-03" ,(hm 12 30) ,(hm 13 30) "" #f)
      ("Dentist 16:00-17:30" "Dentist" "2027-03-03" "2027-03-03" ,(hm 16 0) ,(hm 17 30) "" #f)
      ("Planning tomorrow 14:00–15:30" "Planning" "2026-12-31" "2026-12-31" ,(hm 14 0) ,(hm 15 30) "" #f)
      ("Night train fri 22:30-1:15" "Night train" "2027-01-01" "2027-01-01" ,(hm 22 30) ,(hm 25 15) "" #f)
      ("Call Mum today" "Call Mum" "2026-12-30" "2026-12-30" #f #f "" #f)
      ("Call Mum wed" "Call Mum" "2026-12-30" "2026-12-30" #f #f "" #f)
      ("Standup wed 9:00" "Standup" "2027-01-06" "2027-01-06" ,(hm 9 0) ,(hm 10 0) "" #f)
      ("Standup wed 11:00" "Standup" "2026-12-30" "2026-12-30" ,(hm 11 0) ,(hm 12 0) "" #f)
      ("Retro next wed" "Retro" "2027-01-06" "2027-01-06" #f #f "" #f)
      ("Retro next week 9am" "Retro" "2027-01-06" "2027-01-06" ,(hm 9 0) ,(hm 10 0) "" #f)
      ("Trip 12-14 jan" "Trip" "2027-01-12" "2027-01-14" #f #f "" #f)
      ("Trip 30 dec 2027" "Trip" "2027-12-30" "2027-12-30" #f #f "" #f)
      ("Trip dec 28" "Trip" "2027-12-28" "2027-12-28" #f #f "" #f)
      ("Leave 2027-05-01 all day" "Leave" "2027-05-01" "2027-05-01" #f #f "" #f)
      ("Check +3w" "Check" "2027-01-20" "2027-01-20" #f #f "" #f)
      ("Gym for 2 hours 18:00" "Gym" "2027-03-03" "2027-03-03" ,(hm 18 0) ,(hm 20 0) "" #f)
      ("Gym 18:00 for 1h30" "Gym" "2027-03-03" "2027-03-03" ,(hm 18 0) ,(hm 19 30) "" #f)
      ("Ask for 2 days" "Ask for 2 days" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Meet at 3" "Meet" "2027-03-03" "2027-03-03" ,(hm 3 0) ,(hm 4 0) "" #f)
      ("Meet at 3 Harbour Row fri" "Meet" "2027-01-01" "2027-01-01" #f #f "3 Harbour Row" #f)
      ("Meet at Sam’s at 7pm" "Meet" "2027-03-03" "2027-03-03" ,(hm 19 0) ,(hm 20 0) "Sam’s" #f)
      ("Buy 3 apples" "Buy 3 apples" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Walk /nowhere" "Walk /nowhere" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Pay 31 feb" "Pay 31 feb" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Review 14-12 jan" "Review 14-12 jan" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("Gym every tue 18:00" "Gym" "2027-03-09" "2027-03-09" ,(hm 18 0) ,(hm 19 0) "" #f)
      ("Dinner tue 9 feb 8am" "Dinner" "2027-02-09" "2027-02-09" ,(hm 8 0) ,(hm 9 0) "" #f)
      ("Trip fri jan 8" "Trip" "2027-01-08" "2027-01-08" #f #f "" #f))))

(test "a range across twelve ends after midday, and one from late to early runs overnight"
  (check-lines 24
    `(("lunch with Ana fri 12:30-1:30" "lunch with Ana" "2027-01-01" "2027-01-01" ,(hm 12 30) ,(hm 13 30) "" #f)
      ("lunch tomorrow 12-1" "lunch" "2026-12-31" "2026-12-31" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("work fri 9 to 5" "work" "2027-01-01" "2027-01-01" ,(hm 9 0) ,(hm 17 0) "" #f)
      ("shift fri 22:00-01:00" "shift" "2027-01-01" "2027-01-01" ,(hm 22 0) ,(hm 25 0) "" #f))))

(test "a range of days from a weekday whose time has passed keeps all its days"
  ;; It is Wednesday 10:42.
  (check-lines 24
    `(("conf wed-fri 9am-5pm" "conf" "2027-01-06" "2027-01-08" ,(hm 9 0) ,(+ (* 2 1440) (hm 17 0)) "" #f))))

(test "a line reads dotted times, noon and lengths of hours, but leaves them in a title"
  (check-lines 24
    `(("coffee fri 3.30pm" "coffee" "2027-01-01" "2027-01-01" ,(hm 15 30) ,(hm 16 30) "" #f)
      ("coffee fri 10.00" "coffee" "2027-01-01" "2027-01-01" ,(hm 10 0) ,(hm 11 0) "" #f)
      ("lunch at noon fri" "lunch" "2027-01-01" "2027-01-01" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("lunch 1pm for 1.5h" "lunch" "2027-03-03" "2027-03-03" ,(hm 13 0) ,(hm 14 30) "" #f)
      ("lunch 1pm for an hour" "lunch" "2027-03-03" "2027-03-03" ,(hm 13 0) ,(hm 14 0) "" #f)
      ("High Noon fri" "High Noon" "2027-01-01" "2027-01-01" #f #f "" #f)
      ("Python 3.12 upgrade" "Python 3.12 upgrade" "2027-03-03" "2027-03-03" #f #f "" #f))))

(test "with the 12-hour clock a bare hour from 1 to 7 is the afternoon"
  (check-lines 12
    `(("a fri 3" "a" "2027-01-01" "2027-01-01" ,(hm 15 0) ,(hm 16 0) "" #f)
      ("a fri 9" "a" "2027-01-01" "2027-01-01" ,(hm 9 0) ,(hm 10 0) "" #f)
      ("a at 12" "a" "2027-03-03" "2027-03-03" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("a at 3:30" "a" "2027-03-03" "2027-03-03" ,(hm 15 30) ,(hm 16 30) "" #f)
      ("a 03:30" "a" "2027-03-03" "2027-03-03" ,(hm 3 30) ,(hm 4 30) "" #f)
      ("a 15:00" "a" "2027-03-03" "2027-03-03" ,(hm 15 0) ,(hm 16 0) "" #f)
      ("a 9-10:15am" "a" "2027-03-03" "2027-03-03" ,(hm 9 0) ,(hm 10 15) "" #f)
      ("a 11-1pm" "a" "2027-03-03" "2027-03-03" ,(hm 11 0) ,(hm 13 0) "" #f)
      ("a 3-4pm" "a" "2027-03-03" "2027-03-03" ,(hm 15 0) ,(hm 16 0) "" #f)
      ("a 12am" "a" "2027-03-03" "2027-03-03" 0 60 "" #f))))

(test "a date alone is read for a jump, and anything else is not a date"
  (for-each
    (lambda (row)
      (check-equal? (cdr row)
        (let ([date (calendar/words:read-date (car row) today)]) (and date (plain-date->iso8601 date)))))
    '(("12 jan" . "2027-01-12") ("fri" . "2027-01-01") ("next month" . "2027-01-30") ("+3w" . "2027-01-20")
      ("2027-05-01" . "2027-05-01") ("jan 12" . "2027-01-12") ("today" . "2026-12-30") ("tue 9 feb" . "2027-02-09")
      ("blorp" . #f) ("12 jan 3pm" . #f) ("" . #f))))

;; A line typed for a time dragged on the grid: from 14:15 to 16:00 on the day
;; at point, or whole days from it to two days on.
(test "a line that names no time takes the times dragged, and one that names no date the days dragged"
  (let ([dragged (cons (hm 14 15) (hm 16 0))]
        [later (make-plain-date 2027 3 5)])
    (for-each
      (lambda (row)
        (check-equal? (cdr row) (read-over (car row) point dragged 24)))
      `(("Review" "Review" "2027-03-03" "2027-03-03" ,(hm 14 15) ,(hm 16 0) "" #f)
        ("Review fri" "Review" "2027-01-01" "2027-01-01" ,(hm 14 15) ,(hm 16 0) "" #f)
        ("Review 9am" "Review" "2027-03-03" "2027-03-03" ,(hm 9 0) ,(hm 10 0) "" #f)
        ("Review for 30m" "Review" "2027-03-03" "2027-03-03" ,(hm 14 15) ,(hm 14 45) "" #f)
        ("Review all day" "Review" "2027-03-03" "2027-03-03" #f #f "" #f)))
    (for-each
      (lambda (row)
        (check-equal? (cdr row) (read-over (car row) later #f 24)))
      '(("Trip" "Trip" "2027-03-03" "2027-03-05" #f #f "" #f)
        ("Trip 12 jan" "Trip" "2027-01-12" "2027-01-12" #f #f "" #f)))))

(test "a range typed with a dash or to is read whole, spaced or not"
  (check-lines 24
    `(("lunch 12 - 1pm" "lunch" "2027-03-03" "2027-03-03" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("lunch 12- 1pm" "lunch" "2027-03-03" "2027-03-03" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("lunch 12 -1pm" "lunch" "2027-03-03" "2027-03-03" ,(hm 12 0) ,(hm 13 0) "" #f)
      ("standup 9:00 - 9:15" "standup" "2027-03-03" "2027-03-03" ,(hm 9 0) ,(hm 9 15) "" #f)
      ("sync 9am to 11am" "sync" "2027-03-03" "2027-03-03" ,(hm 9 0) ,(hm 11 0) "" #f)
      ("sync at 2 - 4pm" "sync" "2027-03-03" "2027-03-03" ,(hm 14 0) ,(hm 16 0) "" #f)
      ("conf 30 dec - 3 jan" "conf" "2026-12-30" "2027-01-03" #f #f "" #f)
      ("meeting 31 dec-2 jan" "meeting" "2026-12-31" "2027-01-02" #f #f "" #f)
      ("trip dec 30-jan 2" "trip" "2026-12-30" "2027-01-02" #f #f "" #f)
      ("trip dec 30 - 3 jan" "trip" "2026-12-30" "2027-01-03" #f #f "" #f)
      ("trip 12 - 14 jan" "trip" "2027-01-12" "2027-01-14" #f #f "" #f)
      ("trip 12 jan to 14 jan" "trip" "2027-01-12" "2027-01-14" #f #f "" #f)
      ("trip 12 jan - 14" "trip" "2027-01-12" "2027-01-14" #f #f "" #f)
      ("trip fri-sun" "trip" "2027-01-01" "2027-01-03" #f #f "" #f)
      ("trip fri to sun 9am" "trip" "2027-01-01" "2027-01-03" ,(hm 9 0) ,(+ (* 2 1440) (hm 10 0)) "" #f)))
  (check-lines 12
    `(("lunch 12 to 1pm" "lunch" "2027-03-03" "2027-03-03" ,(hm 12 0) ,(hm 13 0) "" #f))))

(test "a range of which half cannot be read takes neither half"
  (check-lines 24
    `(("party 31 dec - 31 feb" "party 31 dec - 31 feb" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("party 30 jan - 2" "party 30 jan - 2" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("a 9am - 25" "a 9am - 25" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("a 25 - 3pm" "a 25 - 3pm" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("x fri 9pm - sat 1am" "x 9pm - sat 1am" "2027-01-01" "2027-01-01" #f #f "" #f))))

(test "a dash or to between other words is left in the title"
  (check-lines 24
    `(("walk 3pm to the park" "walk to the park" "2027-03-03" "2027-03-03" ,(hm 15 0) ,(hm 16 0) "" #f)
      ("call 1 to 1 with Dee" "call 1 to 1 with Dee" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("buy 2 - 3 kg of flour" "buy 2 - 3 kg of flour" "2027-03-03" "2027-03-03" #f #f "" #f)
      ("tea at 3 - 4 Harbour Row" "tea" "2027-03-03" "2027-03-03" #f #f "3 - 4 Harbour Row" #f)
      ("e-mail Jan-Erik" "e-mail Jan-Erik" "2027-03-03" "2027-03-03" #f #f "" #f))))

(define (repeat-of repeat)
  (and repeat
       (list (calendar/words:repeat-frequency repeat) (calendar/words:repeat-interval repeat) (calendar/words:repeat-days repeat)
         (calendar/words:repeat-month-days repeat)
         (let ([until (calendar/words:repeat-until repeat)]) (and until (plain-date->iso8601 until)))
         (calendar/words:repeat-count repeat))))

(define (line-of text) (calendar/words:read-line text today now point point #f 24 60 '("Home")))

(test "make one repeat: every tue, every other week and until in one line"
  (for-each
    (lambda (row)
      (let ([line (line-of (car row))])
        (check-equal? (cdr row)
          (list (calendar/words:line-title line) (plain-date->iso8601 (calendar/words:line-first line))
            (repeat-of (calendar/words:line-repeat line)) (calendar/words:line-unread line)))))
    '(("standup every weekday 9am" "standup" "2027-03-03" (weekly 1 ((0 . 1) (0 . 2) (0 . 3) (0 . 4) (0 . 5)) () #f #f) #f)
      ("yoga every other tue until june" "yoga" "2027-03-09" (weekly 2 ((0 . 2)) () "2027-06-30" #f) #f)
      ("rent monthly" "rent monthly" "2027-03-03" #f #f)
      ("rent every month on the 1st" "rent" "2027-04-01" (monthly 1 () (1) #f #f) #f)
      ("swim every week 18:00 until 30 jun 2027" "swim" "2027-03-03" (weekly 1 () () "2027-06-30" #f) #f)
      ("run every tue and thu 7am, 10 times" "run" "2027-03-04" (weekly 1 ((0 . 2) (0 . 4)) () #f 10) #f)
      ("tea every blue moon" "tea every blue moon" "2027-03-03" #f "every blue moon"))))

(test "when a form's line says when: dates, times, lengths and many days"
  (for-each
    (lambda (row)
      (let-values ([(when why) (calendar/words:read-when (car row) today point 24)])
        (check-equal? (cdr row)
          (if when
              (list (plain-date->iso8601 (calendar/words:when-first when)) (plain-date->iso8601 (calendar/words:when-last when))
                (calendar/words:when-start when) (calendar/words:when-end when))
              why))))
    `(("9:30-10" "2027-03-03" "2027-03-03" ,(hm 9 30) ,(hm 10 0))
      ("wed 30 dec 2026 12:30-13:30" "2026-12-30" "2026-12-30" ,(hm 12 30) ,(hm 13 30))
      ("fri 14:00-15:30" "2027-01-01" "2027-01-01" ,(hm 14 0) ,(hm 15 30))
      ("12-14 jan 2027" "2027-01-12" "2027-01-14" #f #f)
      ("all day" "2027-03-03" "2027-03-03" #f #f)
      ("tomorrow 3 pm" "2026-12-31" "2026-12-31" ,(hm 15 0) #f)
      ("3pm for 45m" "2027-03-03" "2027-03-03" ,(hm 15 0) ,(hm 15 45))
      ("1pm-2pm friday" "2027-01-01" "2027-01-01" ,(hm 13 0) ,(hm 14 0))
      ("fri 18:00 - sun 12:00" "2027-01-01" "2027-01-03" ,(hm 18 0) ,(+ 2880 (hm 12 0)))
      ("22:00-midnight" "2027-03-03" "2027-03-04" ,(hm 22 0) ,(hm 24 0))
      ("noon" "2027-03-03" "2027-03-03" ,(hm 12 0) #f)
      ("9.30-10.15" "2027-03-03" "2027-03-03" ,(hm 9 30) ,(hm 10 15))
      ("blorp" . "Not a time: blorp")
      ("12 jan 2027 - 10 jan 2027" . "It ends before it starts")
      ("9:00 for 3 weeks" . "Not a time: 9:00 for 3 weeks"))))

(test "move to: a date, a time or both, and never a range"
  (for-each
    (lambda (row)
      (let-values ([(date minute) (calendar/words:read-move (car row) today point 24)])
        (check-equal? (cdr row) (list (and date (plain-date->iso8601 date)) minute))))
    `(("next fri 10:00" "2027-01-01" ,(hm 10 0))
      ("fri" "2027-01-01" #f)
      ("10:00" #f ,(hm 10 0))
      ("to tomorrow at 3pm" "2026-12-31" ,(hm 15 0))
      ("10:00-11:00" #f #f)
      ("12-14 jan" #f #f)
      ("blorp" #f #f))))

(test "a day of every month named in words makes that series, and one not read makes none"
  (define (repeat-of text)
    (let ([line (line-of text)])
      (let ([r (calendar/words:line-repeat line)])
        (list (calendar/words:line-title line)
          (and r (calendar/words:repeat-days r))
          (and r (calendar/words:repeat-month-days r))
          (calendar/words:line-unread line)))))
  (check-equal? '("board meeting" ((1 . 1)) () #f) (repeat-of "board meeting first monday of every month 10:00"))
  (check-equal? '("rent" () (1) #f) (repeat-of "rent 1st of every month"))
  (check-equal? "of every month" (list-ref (repeat-of "dues first and third of every month") 3)))
