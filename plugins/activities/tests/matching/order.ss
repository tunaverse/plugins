#!tuna
(import (tuna) (test) (activities store) (activities-test files) (activities-test made))

(define made activities-test/made:made)
(define along activities-test/made:along)

(activities-test/made:register! 1)

(define recordings
  (vector
    (list "ride.fit" (made 'cycling 0 3600 "Computer" (along 8) '(power . 200)))
    (list "watch-1.fit" (made 'cycling 0 1500 "Watch" '(heart-rate . 140)))
    (list "watch-2.fit" (made 'cycling 1600 2000 "Watch" '(heart-rate . 150)))
    (list "day.lst" (made 'other 0 36000 "Band" '(heart-rate . 90)))
    (list "run.lst" (made 'running 10000 1800 "Phone" (along 3)))
    (list "run.fit" (made 'running 10020 1800 "Watch" (along 3)))
    (list "hill.lst" (made 'cycling 20000 1800 #f))
    (list "walk.lst" (made 'walking 30000 1000 "Phone"))
    (list "walk-part.lst" (made 'hiking 30500 1000 "Watch"))
    (list "parts.lst" (made 'running 50000 1000 #f) (cons '(place . 2) (made 'running 50005 1000 #f)))))

(test "imported in the order given"
  (for-each (lambda (i) (apply activities-test/made:import! (vector-ref recordings i)))
    (call-with-input-file (activities-test/files:path "order") read))
  (call-with-output-file (activities-test/files:path "grouping")
    (lambda (p)
      (write (map (lambda (names)
                    (let ([a (activities-test/made:of (car names))])
                      (list names (map activities/store:recording-lent (activities/store:recordings a))
                        (activities/store:samples a 'heart-rate))))
               (activities-test/made:grouping))
        p))))
