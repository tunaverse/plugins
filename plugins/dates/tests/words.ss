#!tuna
(import (tuna) (test) (dates words) (only (datetime) make-plain-date plain-date->iso8601))

;; A Wednesday.
(define today (make-plain-date 2026 12 30))

(define (date text) (let ([d (dates/words:read-date text today)]) (and d (plain-date->iso8601 d))))
(define (each-as? read cases) (for-each (lambda (case) (check-equal? case (cons (car case) (read (car case))))) cases))

(test "a date is read as people write it"
  (each-as? date
    '(("today" . "2026-12-30") ("Tomorrow" . "2026-12-31") ("wed" . "2026-12-30") ("next wed" . "2027-01-06") ("fri" . "2027-01-01")
      ("next month" . "2027-01-30") ("12 jan" . "2027-01-12") ("January 12, 2028" . "2028-01-12") ("tue 12 jan" . "2027-01-12") ("31" . "2026-12-31")
      ("5th" . "2027-01-05") ("29 feb" . "2028-02-29") ("+3" . "2027-01-02") ("+2w" . "2027-01-13") ("2027-01-12" . "2027-01-12"))))

(test "what names no date is refused"
  (each-as? date '(("" . #f) ("someday" . #f) ("32" . #f) ("30 feb" . #f) ("2027-02-30" . #f) ("jan" . #f) ("+" . #f) ("fri sat" . #f))))

(test "a date and a time as written are read as themselves"
  (each-as? date (map (lambda (month) (let ([d (make-plain-date 2027 month 28)]) (cons (dates/words:write-date d) (plain-date->iso8601 d)))) '(1 2 3 4 5 6 7 8 9 10 11 12)))
  (for-each
    (lambda (clock) (check-equal? '() (filter (lambda (t) (not (eqv? t (dates/words:read-time (dates/words:write-time t clock) clock)))) (iota 1440))))
    '(12 24)))

(define (time clock) (lambda (text) (let ([t (dates/words:read-time text clock)]) (and t (dates/words:write-time t 24)))))

(test "a time is read as people write it, a lone hour by the clock"
  (each-as? (time 24) '(("9" . "9:00") ("3p" . "15:00") ("3 PM" . "15:00") ("12am" . "0:00") ("0930" . "9:30") ("9.30" . "9:30") ("noon" . "12:00") ("15:30" . "15:30")
                        ("" . #f) ("25" . #f) ("9:5" . #f) ("9:60" . #f) ("13pm" . #f) ("soon" . #f)))
  (each-as? (time 12) '(("3" . "15:00") ("9" . "9:00") ("03" . "3:00") ("3a" . "3:00"))))

(define (offered text) (map (lambda (t) (dates/words:write-time t 24)) (dates/words:times text 24 605)))

(test "the times offered begin with the likeliest"
  (check-equal? '(48 "10:05" "10:30") (let ([all (offered "")]) (list (- (length all) 1) (car all) (cadr all))))
  (check-equal? '("9:00" "9:15" "9:30" "9:45" "21:00") (list-head (offered "9") 5))
  (check-equal? '("15:00" "15:15" "15:30" "15:45") (offered "3p"))
  (check-equal? '("9:20" "9:30" "10:00") (list-head (offered "9:20") 3))
  (check-equal? '() (offered "x")))
