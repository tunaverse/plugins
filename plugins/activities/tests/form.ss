#!tuna
(import (tuna) (test) (activities figures))

(define (refused message recordings)
  (check-raises (lambda (c) (and (message-condition? c) (equal? message (condition-message c))))
    (derive-recordings recordings)))

(define ok '((sport . running) (start . 0) (figures (elapsed-time . 1))))

(define (with key value)
  (cons (cons key value) (remp (lambda (p) (eq? (car p) key)) ok)))

(test "each fault of the form is refused by its message"
  (refused "holds no activity" '())
  (refused "a value of the wrong type" 'nothing)
  (refused "a value of the wrong type" '(5))
  (refused "an unknown key" (list (with 'colour "red")))
  (refused "a key is missing" '(((start . 0) (figures (elapsed-time . 1)))))
  (refused "a key is missing" '(((sport . running) (figures (elapsed-time . 1)))))
  (refused "a key is given twice" (list (cons '(sport . cycling) ok)))
  (refused "a value of the wrong type" (list (with 'sport "running")))
  (refused "a value of the wrong type" (list (with 'start "noon")))
  (refused "a value of the wrong type" (list (with 'start +nan.0)))
  (refused "a value of the wrong type" (list (with 'place 0)))
  (refused "a value of the wrong type" (list (with 'name 'x)))
  (refused "a value of the wrong type" (list (with 'figures '((distance . "far")))))
  (refused "a key is missing" (list (with 'series `((heart-rate . ,(vector 1))))))
  (refused "series of two lengths" (list (with 'series `((time . ,(vector 0 1)) (heart-rate . ,(vector 1))))))
  (refused "a value of the wrong type" (list (with 'series '((time 0 1)))))
  (refused "a value of the wrong type" (list (with 'series `((time . ,(vector 0 'one))))))
  (refused "a key is missing" (list (with 'laps '(((distance . 1))))))
  (refused "a value of the wrong type" (list (with 'laps '(((start . 0) (distance . #t))))))
  (refused "two recordings of one place" (list ok (with 'place 1)))
  (for-each (lambda (zone) (refused "a zone is not +HH:MM or -HH:MM within 14 hours" (list (with 'zone zone))))
    '("2" "+2:00" "+14:01" "+02:60" "02:00" "+aa:00")))

(test "a zone of 14 hours, and a sport, a figure and a series no table names, are kept"
  (let ([d (car (derive-recordings (list `((sport . kite-flying) (start . 0) (zone . "-14:00")
                                           (figures (knots . 12))
                                           (series (time . #(0 1)) (string-out . #(10 20)))))))])
    (check-equal? '(kite-flying "-14:00") (list (derived-sport d) (derived-zone d)))
    (check-equal? 12. (cdr (assq 'knots (derived-figures d))))
    (check (assq 'string-out (derived-series d)))))

(test "a finite number that gives a time or a figure no activity has is refused"
  (define (run . rest) `((sport . running) (start . 0) ,@rest))
  (define (series times . more) `(series (time . ,(list->vector times)) ,@more))
  (refused "a value out of range" (list (run (series '(0 1 2) '(altitude . #(1e308 1e308 1e308))))))
  (refused "a value out of range" (list (run (series '(-1e308 1e308)))))
  (refused "a value out of range" (list (with 'start 1e17)))
  (refused "a value out of range" (list (with 'start 1700000000000)))
  (refused "a value out of range" (list (with 'figures '((elapsed-time . 1e300)))))
  (refused "a value out of range" (list (run (series '(0 10)) '(laps ((start . -1e308)) ((start . 1e308)))))))
