#!tuna
(import (tuna) (test) (health store) (health days))

(define phone (health/store:phone-id (health/store:pair! "/made-up")))

(define bodies 0)

(define (deliver! samples totals)
  (set! bodies (+ bodies 1))
  (health/store:deliver! phone (string->utf8 (number->string bodies))
    (health/store:delivery bodies bodies "test-phone" samples '() totals)))

(define march-first (day-of 2025 3 1))

;; HOURS after midnight UTC of 1 March 2025, less than none for the day
;; before.
(define (at hours) (+ (* march-first ms-a-day) (* hours 3600000)))

(define (s type uid start . options) (health/store:sample type uid start options))

(define (days-of name)
  (let ([found (find (lambda (type) (string=? (car type) name)) (health/store:days))])
    (if found (caddr found) '())))

(define (vector-take v n) (map (lambda (i) (vector-ref v i)) (iota n)))

(test "days are counted back and forth, and a date that is none is #f"
  (check-equal? '(2025 3 1) (call-with-values (lambda () (day-parts march-first)) list))
  (check-equal? "2025-03-01" (day->string march-first))
  (check-equal? march-first (string->day "2025-03-01"))
  (check-equal? 5 (weekday march-first))
  (check-equal? 0 (day-of 1970 1 1))
  (check-equal? (day-of 2025 3 1) (add-months (day-of 2024 12 31) 3))
  (check-equal? #f (string->day "soon")))

(test "a day with no total from the phone adds up its records, from the one app that has the most"
  (deliver! (list (s "steps" "a" (at 8) (cons 'number 100) (cons 'app "watch") (cons 'zone "+00:00"))
                  (s "steps" "b" (at 9) (cons 'number 200) (cons 'app "watch") (cons 'zone "+00:00"))
                  (s "steps" "c" (at 8) (cons 'number 250) (cons 'app "phone") (cons 'zone "+00:00")))
    '())
  (check-equal? (list march-first 3 300.) (vector-take (car (days-of "steps")) 3)))

(test "a day's total from the phone comes with it, also for a day with no record"
  (deliver! '() '(("steps" "2025-03-01" 420 "count") ("steps" "2025-03-03" 7 "count")))
  (let ([days (days-of "steps")])
    (check-equal? (list march-first (+ march-first 2)) (map (lambda (d) (vector-ref d 0)) days))
    (check-equal? '(420. 7.) (map (lambda (d) (vector-ref d 7)) days))
    (check-equal? 0 (vector-ref (cadr days) 1))))

(test "a day is the one where the record was made, and a night the one it ends"
  (deliver! (list (s "weight" "tokyo" (at 20) (cons 'number 70) (cons 'zone "Asia/Tokyo"))
                  (s "weight" "la" (at 5) (cons 'number 71) (cons 'zone "America/Los_Angeles"))
                  (s "weight" "plus" (at 23) (cons 'number 72) (cons 'zone "+02:00"))
                  (s "sleep" "n" (at -1) (cons 'end (at 7)) (cons 'number 28800) (cons 'zone "+00:00")
                     (cons 'children (list (s "sleep_stage" "d" (at 0) (cons 'end (at 2)) (cons 'label "deep") (cons 'zone "+00:00"))))))
    '())
  (check-equal? (list (- march-first 1) (+ march-first 1)) (map (lambda (d) (vector-ref d 0)) (days-of "weight")))
  (check-equal? (list march-first) (map (lambda (d) (vector-ref d 0)) (days-of "sleep")))
  (let ([night (car (health/store:records "sleep" march-first march-first))])
    (check-equal? (list march-first (at -1) (at 7) 0 28800.) (vector-take night 5))
    (check-equal? '("deep") (map (lambda (stage) (vector-ref stage 6)) (vector-ref night 9))))
  (check-equal? '() (health/store:records "sleep" (- march-first 1) (- march-first 1))))

(test "what is measured has its lowest, highest and mean, and what was measured second"
  (deliver! (list (s "blood_pressure" "p" (at 1) (cons 'number 120) (cons 'second 80) (cons 'zone "+00:00"))
                  (s "blood_pressure" "q" (at 2) (cons 'number 130) (cons 'second 86) (cons 'zone "+00:00")))
    '())
  (let ([day (car (days-of "blood_pressure"))])
    (check-equal? '(120. 130. 125. 83.) (map (lambda (i) (vector-ref day i)) '(3 4 5 6)))))

(test "the hours of a day are by the record's own clock, and each app's apart"
  (deliver! (list (s "distance" "h1" (at 8) (cons 'number 10) (cons 'app "watch") (cons 'zone "+01:00"))
                  (s "distance" "h2" (at 8) (cons 'number 4) (cons 'app "phone") (cons 'zone "+01:00")))
    '())
  (check-equal? '(9 9) (map (lambda (h) (vector-ref h 1)) (health/store:hours "distance" march-first march-first)))
  (check-equal? '(4. 10.) (list-sort < (map (lambda (h) (vector-ref h 4)) (health/store:hours "distance" march-first march-first)))))

(test "a deletion takes a day with it"
  (health/store:deliver! phone (string->utf8 "gone")
    (health/store:delivery 100 100 #f '() '(("weight" . "tokyo") ("weight" . "la") ("weight" . "plus")) '()))
  (check-equal? '() (days-of "weight")))

