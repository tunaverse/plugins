#!tuna
(import (tuna) (test) (activities store) (activities-fit-test files) (activities-fit))

(define write! activities-fit-test/files:write!)
(define path activities-fit-test/files:path)

(define start 1700000000)
(define (at s) (+ start s))

(define (record s . fields) `(record (timestamp . ,(at s)) ,@fields))
(define (records from to distance-at . fields)
  (map (lambda (s) (apply record s `(distance . ,(distance-at s)) fields))
    (map (lambda (i) (+ from (* 10 i))) (iota (+ 1 (quotient (- to from) 10))))))

(define (run m) `(session (start-time . ,(at m)) (sport . 1)))

;; The files share their times, so what an earlier one left would be joined
;; with this one.
(define (import! name messages)
  (for-each activities/store:delete! (activities/store:activities))
  (activities/store:import-file! (write! (path name) messages)))

(define (activities-of o)
  (check-equal? 'added (activities/store:outcome-status o))
  (activities/store:outcome-activities o))

(define (series a name) (cdr (car (activities/store:samples a name))))

(define (values-of v) (map (lambda (i) (let ([x (flvector-ref v i)]) (if (flnan? x) #f x))) (iota (flvector-length v))))

(test "each session is an activity, a transition left out, with its own records, laps, figures and distance from 0"
  (let* ([o (import! "tri.fit"
              `((file-id (manufacturer . 1) (product-name . "Watch 3"))
                ,@(records 0 100 (lambda (s) (* 3 s)) '(heart-rate . 120))
                ,@(records 110 150 (lambda (s) (* 3 s)))
                ,@(records 160 260 (lambda (s) (+ 480 (* 8 (- s 160)))) '(heart-rate . 140))
                (lap (start-time . ,(at 0)) (elapsed . 100.0) (distance . 300.0))
                (lap (start-time . ,(at 160)) (elapsed . 100.0) (distance . 800.0))
                (session (start-time . ,(at 0)) (sport . 5) (sub-sport . 18) (elapsed . 100.0) (distance . 300.0) (calories . 10)
                         (heart-rate . 121))
                (session (start-time . ,(at 110)) (sport . 3) (elapsed . 40.0))
                (session (start-time . ,(at 160)) (sport . 2) (elapsed . 100.0))))]
         [found (list-sort (lambda (a b) (< (activities/store:activity-start a) (activities/store:activity-start b)))
                  (activities-of o))])
    (check-equal? '(open-water-swimming cycling) (map activities/store:activity-sport found))
    (check-equal? (list (at 0) (at 160)) (map activities/store:activity-start found))
    (check-equal? '("Watch 3" "Watch 3") (map activities/store:activity-device found))
    (let ([swim (car found)] [ride (cadr found)])
      (check-equal? '(300. 41840. 121.)
        (map (lambda (n) (activities/store:figure swim n)) '(distance energy average-heart-rate)))
      (check-equal? 0. (flvector-ref (series ride 'distance) 0))
      (check-equal? 800. (activities/store:figure ride 'distance))
      (check-equal? '(0. 800.) (let ([l (car (activities/store:laps ride))]) (list (cdr (assq 'start l)) (cdr (assq 'distance l))))))))

(test "with no session the records are one activity of another sport"
  (let ([a (car (activities-of (import! "nosession.fit" (records 0 100 (lambda (s) (+ 1000 (* 3 s)))))))])
    (check-equal? (list 'other 100. 1300.)
      (list (activities/store:activity-sport a) (activities/store:figure a 'elapsed-time) (activities/store:figure a 'distance)))))

(test "a lap after a session starts belongs to it"
  (let* ([found (list-sort (lambda (a b) (< (activities/store:activity-start a) (activities/store:activity-start b)))
                  (activities-of (import! "laps.fit"
                                   `(,@(records 0 100 (lambda (s) (* 3 s)))
                                     ,@(records 200 300 (lambda (s) (* 3 s)))
                                     (lap (start-time . ,(at 0)) (elapsed . 100.0))
                                     (lap (start-time . ,(at 200)) (elapsed . 50.0))
                                     (lap (start-time . ,(at 250)) (elapsed . 50.0))
                                     ,(run 0) ,(run 200)))))])
    (check-equal? '(1 2) (map (lambda (a) (length (activities/store:laps a))) found))))

(test "a timer stop with a later start begins a stretch, and only then"
  (let ([a (car (activities-of (import! "stop.fit"
                  `(,@(records 0 60 (lambda (s) (* 3 s)))
                    (event (timestamp . ,(at 0)) (event . 0) (event-type . 0))
                    (event (timestamp . ,(at 25)) (event . 0) (event-type . 4))
                    (event (timestamp . ,(at 35)) (event . 0) (event-type . 0))
                    (event (timestamp . ,(at 60)) (event . 0) (event-type . 1))
                    ,(run 0)))))])
    (check-equal? '(0. 0. 0. 0. 1. 1. 1.) (values-of (series a 'stretch)))
    (check-equal? 50. (activities/store:figure a 'timer-time))))

(test "positions are degrees, and a file without them has none"
  (let ([a (car (activities-of (import! "there.fit"
                  `((record (timestamp . ,(at 0)) (lat . 50.0) (long . -10.0) (altitude . 100.0))
                    (record (timestamp . ,(at 10)) (lat . 50.001) (long . -10.0) (altitude . 102.0))
                    ,(run 0)))))])
    (check (< (abs (- 50.0 (flvector-ref (series a 'latitude) 0))) 1e-6))
    (check (< (abs (- -10.0 (flvector-ref (series a 'longitude) 0))) 1e-6))
    (check (< 110 (activities/store:figure a 'distance) 112))
    (check-equal? 102. (activities/store:figure a 'highest)))
  (let ([a (car (activities-of (import! "nowhere.fit" `(,@(records 0 10 (lambda (s) (* 3 s))) ,(run 0)))))])
    (check-equal? '() (activities/store:samples a 'latitude 'longitude))))

(test "a zone is a whole quarter of an hour within 14 hours, and not 0"
  (define (zone name offset)
    (activities/store:activity-zone
      (car (activities-of (import! name
                            `(,@(records 0 10 (lambda (s) (* 3 s)))
                              ,(run 0)
                              (activity (timestamp . ,(at 10)) (local-timestamp . ,(+ (at 10) offset)))))))))
  (check-equal? '(#f #f #f "+05:45" "-03:30")
    (map zone '("z0.fit" "z7.fit" "z27.fit" "z545.fit" "z330.fit")
         (list 0 (* 7 60) (* 27 3600) (* 345 60) (* -210 60)))))

(test "sports come from the sport and sub-sport"
  (define (sport-of name sport sub)
    (activities/store:activity-sport
      (car (activities-of (import! name `(,@(records 0 10 (lambda (s) (* 3 s)))
                                          (session (start-time . ,(at 0)) (sport . ,sport) (sub-sport . ,sub))))))))
  (check-equal? '(trail-running treadmill-running gravel-cycling virtual-cycling pool-swimming indoor-rowing strength yoga other)
    (map sport-of '("a.fit" "b.fit" "c.fit" "d.fit" "e.fit" "f.fit" "g.fit" "h.fit" "i.fit")
         '(1 1 2 2 5 15 10 10 9) '(3 1 46 58 17 14 20 43 0))))

(test "a session with no records keeps its given time"
  (let ([a (car (activities-of (import! "gym.fit" `((session (start-time . ,(at 0)) (sport . 10) (sub-sport . 20) (elapsed . 1800.0))))))])
    (check-equal? 1800. (activities/store:figure a 'elapsed-time))))

(test "a file with no times, cut short or damaged is unread"
  (check-equal? activities/store:no-times (activities/store:outcome-reason (import! "none.fit" '((file-id (manufacturer . 1))))))
  (let* ([whole (activities-fit-test/files:bytes `(,@(records 0 100 (lambda (s) (* 3 s))) ,(run 0)))]
         [cut (path "cut.fit")])
    (call-with-port (open-file-output-port cut (file-options no-fail))
      (lambda (p) (put-bytevector p whole 0 (- (bytevector-length whole) 9))))
    (check-equal? 'unread (activities/store:outcome-status (activities/store:import-file! cut)))
    (parameterize ([compress-format 'gzip])
      (call-with-port (open-file-output-port (path "cut.fit.gz") (file-options no-fail compressed))
        (lambda (p) (put-bytevector p whole))))
    (let ([packed (call-with-port (open-file-input-port (path "cut.fit.gz")) get-bytevector-all)])
      (call-with-port (open-file-output-port (path "cut.fit.gz") (file-options no-fail))
        (lambda (p) (put-bytevector p packed 0 (div (bytevector-length packed) 2)))))
    (check-equal? 'unread (activities/store:outcome-status (activities/store:import-file! (path "cut.fit.gz"))))))

(test "the device is the product, an Apple one told as Apple's, else the maker, and none for an app without a number of its own"
  (let ([device (lambda (name . id)
                  (activities/store:activity-device
                    (car (activities-of (import! name `((file-id ,@id) ,@(records 0 20 (lambda (s) (* 3 s)))))))))])
    (check-equal? '("Apple Watch7,4" "Runner" "Garmin" #f)
      (list (device "apple.fit" '(manufacturer . 255) '(product-name . "Watch7,4")) (device "app.fit" '(manufacturer . 255) '(product-name . "Runner"))
            (device "garmin.fit" '(manufacturer . 1)) (device "nobody.fit" '(manufacturer . 255))))))
