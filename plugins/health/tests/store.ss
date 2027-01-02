#!tuna
(import (tuna) (test) (test-runner) (health store) (hooks) (sqlite))

(putenv "TZ" "America/Los_Angeles")

(define changes 0)
(hooks:add! health/store:changed (lambda () (set! changes (+ changes 1))))

(define phone (health/store:phone-id (health/store:pair! "/made-up")))

(define hour 3600000)
(define day (* 24 hour))
(define t0 1700000000000)

(define (s type uid start . options) (health/store:sample type uid start options))

;; Each delivery's bytes are its own, as a payload's time of building makes
;; them.
(define bodies 0)

(define (deliver! sequence samples deletions totals)
  (set! bodies (+ bodies 1))
  (health/store:deliver! phone (string->utf8 (number->string bodies))
    (health/store:delivery (+ t0 bodies) sequence "test-phone" samples deletions totals)))

(define (kind name)
  (find (lambda (k) (string=? (health/store:kind-name k) name)) (health/store:types)))

(define (count-of name) (let ([k (kind name)]) (if k (health/store:kind-count k) 0)))

(define (values-of name)
  (map (lambda (p) (vector-ref p 2)) (health/store:series name 0 (* 2 t0) 1000)))

(define (database) (string-append (getenv "HOME") "/.local/share/tuna/health/health.sqlite"))

(define (query sql . arguments)
  (let ([db (sqlite-open (database))])
    (let ([rows (apply sqlite-rows db sql arguments)])
      (sqlite-close db)
      rows)))

(define (night end stages)
  (s "sleep" "night" t0 (cons 'end end) (cons 'number (/ (- end t0) 1000)) (cons 'unit "s")
     (cons 'children (map (lambda (stage) (s "sleep_stage" (car stage) (cdr stage) (cons 'end (+ (cdr stage) hour)) (cons 'label "deep")))
                          stages))))

(test "the database and its folder are readable by the user alone"
  (check-equal? #o700 (get-mode (string-append (getenv "HOME") "/.local/share/tuna/health")))
  (check-equal? #o600 (get-mode (database))))

(test "a record sent again adds nothing, and one that comes back longer replaces the old one"
  (deliver! 1 (list (night (+ t0 (* 6 hour)) (list (cons "a" t0)))) '() '())
  (deliver! 2 (list (night (+ t0 (* 6 hour)) (list (cons "a" t0)))) '() '())
  (check-equal? 1 (count-of "sleep"))
  (deliver! 3 (list (night (+ t0 (* 7 hour)) (list (cons "a" t0) (cons "b" (+ t0 hour))))) '() '())
  (check-equal? 1 (count-of "sleep"))
  (check-equal? '(25200.) (values-of "sleep"))
  (check-equal? 2 (length (health/store:series "sleep_stage" 0 (* 2 t0) 10))))

(test "the same bytes are kept and read once"
  (let ([body (string->utf8 "once")])
    (define (send) (health/store:deliver! phone body (health/store:delivery t0 4 #f (list (s "weight" "w" t0 (cons 'number 70))) '() '())))
    (send)
    (send))
  (check-equal? 1 (count-of "weight"))
  (check-equal? 1 (length (query "select 1 from payload where sequence = 4"))))

(test "a deletion removes a record and beats an older payload that arrives late"
  (deliver! 10 (list (s "weight" "x" (+ t0 day) (cons 'number 71))) '() '())
  (deliver! 12 '() '(("weight" . "x")) '())
  (check-equal? '(70.) (values-of "weight"))
  (deliver! 11 (list (s "weight" "x" (+ t0 day) (cons 'number 71))) '() '())
  (check-equal? '(70.) (values-of "weight"))
  (deliver! 13 (list (s "weight" "x" (+ t0 day) (cons 'number 72))) '() '())
  (check-equal? '(70. 72.) (values-of "weight")))

(test "a deletion takes a sleep stage, and every sample of a record with it"
  (deliver! 20 '() '(("sleep_stage" . "b")) '())
  (check-equal? 1 (length (health/store:series "sleep_stage" 0 (* 2 t0) 10)))
  (deliver! 21 (list (s "heart_rate" "R#1" t0 (cons 'number 60)) (s "heart_rate" "R#2" (+ t0 1000) (cons 'number 61))
                     (s "heart_rate" "S" (+ t0 2000) (cons 'number 62))) '() '())
  (deliver! 22 '() '(("heart_rate" . "R")) '())
  (check-equal? '(62.) (values-of "heart_rate")))

(test "a day's total is the one built last"
  (deliver! 30 '() '() '(("steps" "2026-01-02" 100 "count")))
  (deliver! 29 '() '() '(("steps" "2026-01-02" 50 "count")))
  (check-equal? '(("2026-01-02" . 100.)) (health/store:day-totals "steps" "2026-01-01" "2026-01-31"))
  (deliver! 31 '() '() '(("steps" "2026-01-02" 80 "count")))
  (check-equal? '(("2026-01-02" . 80.)) (health/store:day-totals "steps" "2026-01-01" "2026-01-31"))
  (check-equal? (list "2026-01-02" 80.) (list (health/store:kind-total-date (kind "steps")) (health/store:kind-total (kind "steps")))))

(test "a day sums the records of the app that has most, and the phone's total stands beside it"
  (define at (+ t0 (* 100 day)))
  (define d (div at day))
  (define (walk uid app number)
    (s "walked" uid at (cons 'number number) (cons 'app app) (cons 'zone "+00:00")))
  (define (walked)
    (let ([row (car (caddr (assoc "walked" (health/store:days))))])
      (list (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 7))))
  (deliver! 33 (list (walk "a" "watch" 30) (walk "b" "watch" 40) (walk "c" "phone" 60)) '() '())
  (check-equal? (list d 3 70. #f) (walked))
  (check-equal? '(60. 70.)
    (list-sort < (map (lambda (hour) (vector-ref hour 4)) (health/store:hours "walked" d d))))
  (check-equal? 3 (length (health/store:records "walked" d d)))
  (deliver! 34 '() '() (list (list "walked" "2024-02-22" 100 "count")))
  (check-equal? (list d 3 70. 100.) (walked)))

(test "a type nobody knows keeps every field"
  (deliver! 40 (list (s "flux" "f" t0 (cons 'number 1.21) (cons 'fields '(("jigawatts" . 1.21) ("notes" . "made up"))))) '() '())
  (check-equal? '(1.21) (values-of "flux"))
  (check-equal? '(#("{\"jigawatts\":1.21,\"notes\":\"made up\"}"))
    (query "select fields from record join type on type.id = record.type where type.name = 'flux'")))

(test "an id as long as a uuid comes apart again, in either case"
  (deliver! 41 (list (s "weight" "0f8fad5b-d9cb-469f-a165-70867728950e" (+ t0 (* 2 day)) (cons 'number 73))) '() '())
  (deliver! 42 '() '(("weight" . "0f8fad5b-d9cb-469f-a165-70867728950e")) '())
  (check-equal? '(70. 72.) (values-of "weight")))

(define (bucket number samples low high complete?)
  (s "pulse" "bucket" t0 (cons 'end (+ t0 hour)) (cons 'number number) (cons 'second samples) (cons 'low low) (cons 'high high)
     (cons 'combine (not complete?)) (cons 'label (and complete? "complete"))))

(test "a bucket with part of a window adds to it, and a complete one replaces it"
  (deliver! 50 (list (bucket 60 2 55 65 #f)) '() '())
  (deliver! 51 (list (bucket 90 1 90 90 #f)) '() '())
  (check-equal? '(#(1700000000000 1 70. 55. 90. 3.)) (health/store:series "pulse" 0 (* 2 t0) 10))
  (deliver! 53 (list (bucket 66 6 50 95 #t)) '() '())
  (deliver! 52 (list (bucket 90 1 90 90 #f)) '() '())
  (check-equal? '(#(1700000000000 1 66. 50. 95. 6.)) (health/store:series "pulse" 0 (* 2 t0) 10)))

(test "a period that changes replaces the one it overlaps"
  (define (period uid from to)
    (s "menstruation_period" uid from (cons 'end to) (cons 'supersedes #t)))
  (deliver! 60 (list (period "p1" t0 (+ t0 (* 3 day)))) '() '())
  (deliver! 61 (list (period "p2" t0 (+ t0 (* 5 day)))) '() '())
  (check-equal? 1 (count-of "menstruation_period")))

(test "a long range is thinned to at most the points asked for, and stands for every record"
  (deliver! 70 (map (lambda (i) (s "resting" (format "r~a" i) (+ t0 (* i hour 7)) (cons 'number (+ 50 (mod i 3))))) (iota 500)) '() '())
  (let ([points (health/store:series "resting" t0 (+ t0 (* 500 7 hour)) 50)])
    (check (<= (length points) 50))
    (check-equal? 500 (fold-left + 0 (map (lambda (p) (vector-ref p 1)) points)))
    (check-equal? '(50. 52.) (list (apply min (map (lambda (p) (vector-ref p 3)) points))
                                   (apply max (map (lambda (p) (vector-ref p 4)) points))))))

(test "two deliveries at once are both stored"
  (define (send from)
    (fork-task
      (lambda (restore)
        (deliver! #f (map (lambda (i) (s "spo2" (format "o~a-~a" from i) (+ t0 i) (cons 'number 97))) (iota 500)) '() '()))))
  (let ([one (send 1)] [two (health/store:delivery t0 80 #f
                               (map (lambda (i) (s "spo2" (format "o2-~a" i) (+ t0 i) (cons 'number 98))) (iota 500)) '() '())])
    (let ([other (fork-task (lambda (restore) (health/store:deliver! phone (string->utf8 "two") two)))])
      (test-runner:join one)
      (test-runner:join other)))
  (check-equal? 1000 (count-of "spo2")))

(test "a delivery tells of the change, and marks the phone as heard from"
  (test-runner:wait-until (lambda () (> changes 0)))
  (let ([p (car (health/store:phones))])
    (check-equal? "test-phone" (health/store:phone-device p))
    (check (health/store:phone-seen p))))

(test "a withdrawn phone has no secret, and what it sent stays"
  (health/store:withdraw! phone)
  (check-equal? '() (health/store:phones))
  (check-equal? 1 (count-of "sleep")))

(test "a zone of Z is UTC, whatever this computer's is"
  (define at (+ (* 19800 day) (* 3 hour)))
  (deliver! 80 (list (s "temperature" "z" at (cons 'number 36) (cons 'zone "Z"))) '() '())
  (check-equal? (list 19800 0)
    (let ([r (car (health/store:records "temperature" 19799 19801))])
      (list (vector-ref r 0) (vector-ref r 3)))))

(define (slept uid from stages)
  (s "sleep" uid from (cons 'end (+ from (* 8 hour))) (cons 'number (* 8 3600)) (cons 'supersedes #t)
     (cons 'children (map (lambda (stage) (s "sleep_stage" stage from (cons 'end (+ from hour)) (cons 'label "deep"))) stages))))

(define (nights from)
  (length (health/store:series "sleep" from (+ from day) 10)))

(test "a night goes with its last stage, and an older payload does not bring it back"
  (define at (+ t0 (* 200 day)))
  (deliver! 90 (list (slept "n" at '("n1" "n2"))) '() '())
  (deliver! 92 '() '(("sleep_stage" . "n1")) '())
  (check-equal? 1 (nights at))
  (deliver! 93 '() '(("sleep_stage" . "n2")) '())
  (check-equal? 0 (nights at))
  (deliver! 91 (list (slept "n" at '("n1" "n2"))) '() '())
  (check-equal? 0 (nights at)))

(test "two sessions of one delivery that overlap both stay when sent again"
  (define at (+ t0 (* 210 day)))
  (define both (list (slept "o1" at '("o1a")) (slept "o2" (+ at hour) '("o2a"))))
  (deliver! 95 both '() '())
  (deliver! 96 both '() '())
  (check-equal? 2 (nights at)))

(test "a phone paired again adds nothing twice, and a withdrawn one's figures give way"
  (define at (+ t0 (* 220 day)))
  (define old (health/store:phone-id (health/store:pair! "/made-up")))
  (define new (health/store:phone-id (health/store:pair! "/made-up")))
  (define (send phone built samples totals)
    (health/store:deliver! phone (string->utf8 (format "again ~a ~a" phone built))
      (health/store:delivery built #f "test-phone" samples '() totals)))
  (define (window start number)
    (s "paced" (format "bucket/~a" start) start (cons 'number number) (cons 'second 1) (cons 'combine #t)))
  (define (figures)
    (list (health/store:day-totals "paced" "2026-02-01" "2026-02-02")
      (map (lambda (p) (vector-ref p 2)) (health/store:series "paced" at (+ at day) 10))))
  (send old (+ t0 1) (list (window at 100) (window (+ at hour) 7))
    '(("paced" "2026-02-01" 100000 "count") ("paced" "2026-02-02" 5 "count")))
  (send new (+ t0 2) (list (window at 80)) '(("paced" "2026-02-01" 8000 "count")))
  (health/store:withdraw! old)
  (check-equal? '((("2026-02-01" . 8000.) ("2026-02-02" . 5.)) (80. 7.)) (figures))
  (check-equal? (list "2026-02-02" 5.)
    (let ([k (kind "paced")]) (list (health/store:kind-total-date k) (health/store:kind-total k))))
  (health/store:withdraw! new))
