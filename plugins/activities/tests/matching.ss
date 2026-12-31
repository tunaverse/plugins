#!tuna
(import (tuna) (test) (test-runner) (test-user) (tables) (hooks) (activities store) (activities importing) (activities-test files)
        (activities-test made))

(define register! activities-test/made:register!)
(define made activities-test/made:made)
(define along activities-test/made:along)
(define import! activities-test/made:import!)
(define file! activities-test/made:file!)
(define of activities-test/made:of)
(define files activities-test/made:files)
(define sorted activities-test/made:sorted)
(define grouping activities-test/made:grouping)
(define recording activities-test/made:recording)
(define path activities-test/files:path)

(register! 1)

(define changed '())
(hooks:add! activities/store:changed (lambda (ids) (set! changed (append changed ids))))

(define (changed-by change!)
  (test-user:settle)
  (set! changed '())
  (change!)
  (test-user:settle)
  (list-sort < changed))

(define (series a name)
  (let ([found (activities/store:samples a name)]) (and (pair? found) (cdar found))))

(define (known v)
  (let loop ([i 0] [n 0])
    (if (= i (flvector-length v)) n (loop (+ i 1) (if (flnan? (flvector-ref v i)) n (+ n 1))))))

(define (figure a name) (activities/store:figure a name))

(define (id a) (activities/store:activity-id a))

(define ride #f)

(test "a ride with power from one source and heart rate from another shows both, and says which lends what"
  (set! ride (car (activities/store:outcome-activities (import! "computer.fit" (made 'cycling 0 3600 "Computer" (along 8) '(power . 200))))))
  (let ([before (activities/store:activity-samples-key ride)])
    (check-equal? (list (id ride)) (changed-by (lambda () (import! "watch.fit" (made 'cycling 5 3600 "Watch" '(heart-rate . 150))))))
    (set! ride (of "watch.fit"))
    (check (not (string=? before (activities/store:activity-samples-key ride)))))
  (check-equal? 1 (length (activities/store:activities)))
  (check-equal? '("computer.fit" "watch.fit") (files ride))
  (check-equal? "Computer" (activities/store:activity-device ride))
  (check-equal? (list 200. 150.) (list (figure ride 'average-power) (figure ride 'average-heart-rate)))
  (check-equal? '(() (heart-rate)) (map activities/store:recording-lent (activities/store:recordings ride)))
  (let ([beats (series ride 'heart-rate)])
    (check-equal? 361 (flvector-length beats))
    ;; The watch started 5 s after the computer.
    (check (flnan? (flvector-ref beats 0)))
    (check-equal? 360 (known beats)))
  (check-equal? '(distance heart-rate power speed stretch time) (map car (activities/store:samples ride))))

(test "where the other did not record, a borrowed series has nothing, and laps and figures follow what is there"
  (import! "long.fit" (cons '(laps ((start . 0)) ((start . 1800))) (made 'running 10000 3600 "Computer" (along 3) '(power . 200))))
  (import! "paused.fit"
    (let ([times (append (map (lambda (i) (* 10 i)) (iota 61)) (map (lambda (i) (+ 3000 (* 10 i))) (iota 61)))])
      `((sport . running) (start . ,(activities-test/made:at 10000)) (device . "Strap")
        (series (time . ,(list->vector times))
                (stretch . ,(list->vector (map (lambda (t) (if (< t 3000) 0 1)) times)))
                (heart-rate . ,(list->vector (map (lambda (t) (if (< t 3000) 120 180)) times)))))))
  (let* ([a (of "long.fit")] [beats (series a 'heart-rate)])
    (check-equal? '("long.fit" "paused.fit") (files a))
    (check-equal? 122 (known beats))
    (check (flnan? (flvector-ref beats 180)))
    (check-equal? '(120. 180.) (map (lambda (lap) (cdr (assq 'average-heart-rate lap))) (activities/store:laps a)))
    (check-equal? 150. (figure a 'average-heart-rate))))

(test "at least 80% of the shorter's time and a sport of the same kind make one activity"
  (import! "a.lst" (made 'walking 20000 1000 #f))
  (import! "79.lst" (made 'walking (- 20000 21) 100 #f))
  (import! "80.lst" (made 'hiking (+ 20000 920) 100 #f))
  (import! "run.lst" (made 'running 20100 500 #f))
  (check-equal? '("79.lst") (files (of "79.lst")))
  (check-equal? '("a.lst" "80.lst") (files (of "a.lst")))
  (check-equal? '("run.lst") (files (of "run.lst"))))

(test "a recording of no sport never puts two that cannot be one together, nor two parts of one file"
  (import! "day.lst" (made 'other 40000 36000 #f))
  (import! "day-run.lst" (made 'trail-running 41000 1000 #f))
  (import! "day-ride.lst" (made 'cycling 43000 1000 #f))
  (check-equal? 2 (length (filter (lambda (names) (exists (lambda (n) (member n '("day.lst" "day-run.lst" "day-ride.lst"))) names)) (grouping))))
  (check (not (eqv? (id (of "day-run.lst")) (id (of "day-ride.lst")))))
  (import! "parts.lst" (made 'running 80000 1000 #f) (cons '(place . 2) (made 'running 80010 1000 #f)))
  (check-equal? 2 (length (activities/store:outcome-activities (activities/store:import-file! (path "parts.lst"))))))

(test "a watch stopped and started again joins the one long ride, which is judged by"
  (import! "half-1.fit" (made 'cycling 90000 1500 "Watch" '(heart-rate . 140)))
  (import! "half-2.fit" (made 'cycling 91600 2000 "Watch" '(heart-rate . 160)))
  (check (not (eqv? (id (of "half-1.fit")) (id (of "half-2.fit")))))
  (check-equal? (list-sort < (list (id (of "half-1.fit")) (id (of "half-2.fit"))))
    (changed-by (lambda () (import! "whole.fit" (made 'cycling 90000 3600 "Computer" (along 8) '(power . 200))))))
  (let ([a (of "whole.fit")])
    (check-equal? '("whole.fit" "half-2.fit" "half-1.fit") (files a))
    ;; The id is the first imported's.
    (check-equal? (id a) (id (of "half-1.fit")))
    (check-equal? '(() (heart-rate) (heart-rate)) (map activities/store:recording-lent (activities/store:recordings a)))
    ;; Each stretch from the half that recorded it, and nothing where neither did.
    (let ([beats (series a 'heart-rate)])
      (check-equal? '(140. 160.) (list (flvector-ref beats 0) (flvector-ref beats 360)))
      (check (flnan? (flvector-ref beats 155)))
      (check-equal? 352 (known beats)))
    (check (< (abs (- (figure a 'average-heart-rate) (/ (+ (* 151 140) (* 201 160)) 352.))) 0.01))))

(test "the key of what is worked from the series changes as a second lender leaves and joins"
  (let* ([a (of "whole.fit")]
         [both (activities/store:activity-samples-key a)])
    (define new (activities/store:split! a (activities/store:recording-id (recording a "half-1.fit"))))
    (let ([one (activities/store:activity-samples-key (of "whole.fit"))])
      (check (not (string=? both one)))
      (check-equal? 201 (known (series (of "whole.fit") 'heart-rate)))
      (activities/store:join! (of "whole.fit") (of "half-1.fit"))
      (check-equal? both (activities/store:activity-samples-key (of "whole.fit")))
      (check (not (string=? one (activities/store:activity-samples-key (of "whole.fit")))))
      (check-equal? 352 (known (series (of "whole.fit") 'heart-rate))))))

(test "a device's file goes before another's, one with samples before a summary, then sensors"
  (import! "phone.lst" (made 'running 100000 1000 "Phone" (along 3) '(heart-rate . 100) '(cadence . 80) '(power . 10)))
  (import! "device.fit" (made 'running 100000 1000 "Device" (along 3)))
  (import! "summary.fit" `((sport . running) (start . ,(activities-test/made:at 100000)) (device . "Service") (figures (elapsed-time . 1000) (distance . 3100))))
  (check-equal? '("device.fit" "phone.lst" "summary.fit") (files (of "phone.lst")))
  (import! "heart.lst" (made 'running 102000 1000 "A" '(heart-rate . 100)))
  (import! "power.lst" (made 'running 102000 1000 "B" '(power . 100)))
  (check-equal? '("power.lst" "heart.lst") (files (of "power.lst"))))

(test "a summary alone has its figures, and one chosen as main takes its samples from another"
  (import! "typed.lst" `((sport . running) (start . ,(activities-test/made:at 110000)) (figures (elapsed-time . 1000) (distance . 3000))))
  (let ([a (of "typed.lst")])
    (check-equal? '(3000. 3. 1000.) (list (figure a 'distance) (figure a 'average-speed) (figure a 'moving-time)))
    (check-equal? '() (activities/store:samples a)))
  (import! "beats.fit" (made 'running 110100 800 "Strap" '(heart-rate . 130)))
  (activities/store:choose-main! (of "typed.lst") (activities/store:recording-id (recording (of "typed.lst") "typed.lst")))
  (let ([a (of "typed.lst")])
    (check-equal? '("typed.lst" "beats.fit") (files a))
    (check-equal? '(3000. 130.) (list (figure a 'distance) (figure a 'average-heart-rate)))
    (check-equal? 81 (known (series a 'heart-rate)))
    (check-equal? 100. (flvector-ref (series a 'time) 0))))

(test "a summary chosen as main takes each time from the first that recorded it, its distance going on"
  (import! "sum.lst" `((sport . running) (start . ,(activities-test/made:at 120000)) (figures (elapsed-time . 1000))))
  (import! "early.fit" (made 'running 120000 400 "A" '(heart-rate . 120) (along 3)))
  (import! "late.fit" (made 'running 120500 500 "B" '(heart-rate . 180) (along 4)))
  (activities/store:choose-main! (of "sum.lst") (activities/store:recording-id (recording (of "sum.lst") "sum.lst")))
  (let ([a (of "sum.lst")])
    (check-equal? 92 (flvector-length (series a 'time)))
    (check-equal? 92 (known (series a 'heart-rate)))
    (check-equal? '(0. 1.) (let ([stretch (series a 'stretch)]) (list (flvector-ref stretch 0) (flvector-ref stretch 91))))
    ;; 400 s at 3 m/s, then 500 s at 4 m/s; nothing is added for the time between.
    (check-equal? 3200. (flvector-ref (series a 'distance) 91))))

(test "the chosen main recording gives the figures, and another chosen changes them back"
  (let* ([a (of "computer.fit")] [watch (activities/store:recording-id (recording a "watch.fit"))])
    (check-equal? (list (id a)) (changed-by (lambda () (activities/store:choose-main! a watch))))
    (let ([b (of "computer.fit")])
      (check-equal? (list (id a) "Watch" 150.) (list (id b) (activities/store:activity-device b) (figure b 'average-heart-rate)))
      (check-equal? '("watch.fit" "computer.fit") (files b))
      (check (> (figure b 'distance) 28000.)))
    (activities/store:choose-main! (of "computer.fit") (activities/store:recording-id (recording a "computer.fit")))
    (check-equal? "Computer" (activities/store:activity-device (of "computer.fit")))))

(test "a split makes an activity of the recording's own id, and the rest keep the activity's, its name and notes"
  (let* ([a (of "computer.fit")] [ids (activities/store:activity-recording-ids a)]
         [watch (activities/store:recording-id (recording a "watch.fit"))]
         [new #f])
    (activities/store:rename! a "Ride")
    (activities/store:set-notes! a "windy")
    (check-equal? (list (id a) watch) (changed-by (lambda () (set! new (activities/store:split! (of "computer.fit") watch)))))
    (check-equal? watch new)
    (check-equal? (list (id a) "Ride" "windy" #f)
      (let ([b (of "computer.fit")]) (list (id b) (activities/store:activity-name b) (activities/store:activity-notes b) (figure b 'average-heart-rate))))
    (check-equal? '(#f #f) (let ([b (of "watch.fit")]) (list (activities/store:activity-name b) (activities/store:activity-notes b))))
    (activities/store:set-notes! (of "watch.fit") "from the wrist")
    (check-equal? (list (id a) watch) (changed-by (lambda () (activities/store:join! (of "computer.fit") (of "watch.fit")))))
    (let ([b (of "watch.fit")])
      (check-equal? (list (id a) "Ride" "windy\n\nfrom the wrist" 150.)
        (list (id b) (activities/store:activity-name b) (activities/store:activity-notes b) (figure b 'average-heart-rate))))))

(test "splitting off the recording an activity is named after leaves the activity its id, name and notes"
  (let* ([a (of "computer.fit")] [computer (activities/store:recording-id (recording a "computer.fit"))])
    (check-equal? computer (id a))
    (let ([new (activities/store:split! a computer)])
      (check (not (eqv? new (id a))))
      (check-equal? (list (id a) '("watch.fit") "Ride") (let ([b (of "watch.fit")]) (list (id b) (files b) (activities/store:activity-name b))))
      (check-equal? (list new #f) (let ([b (of "computer.fit")]) (list (id b) (activities/store:activity-name b))))
      (activities/store:join! (of "watch.fit") (of "computer.fit"))
      (check-equal? (list (id a) '("computer.fit" "watch.fit")) (let ([b (of "watch.fit")]) (list (id b) (files b)))))))

(test "the order of sources chooses the main recording where the user chose none, and clearing it takes it back"
  (import! "o1.fit" (made 'running 130000 1000 "Alpha" (along 3) '(power . 100)))
  (import! "o2.fit" (made 'running 130000 1000 "Beta" (along 4)))
  (check-equal? '("o1.fit" "o2.fit") (files (of "o1.fit")))
  (activities/store:prefer-source! "Beta")
  (check-equal? '("Beta") (activities/store:source-order))
  (check-equal? '("o2.fit" "o1.fit") (files (of "o1.fit")))
  (check-equal? 4000. (figure (of "o1.fit") 'distance))
  (check-equal? 100. (figure (of "o1.fit") 'average-power))
  (activities/store:prefer-source! "Alpha")
  (check-equal? '("Alpha" "Beta") (activities/store:source-order))
  (check-equal? "Alpha" (car (activities/store:sources)))
  (check (member "Watch" (activities/store:sources)))
  (activities/store:prefer-source! "Beta")
  (check-equal? '("o2.fit" "o1.fit") (files (of "o1.fit")))
  (activities/store:clear-source-order!)
  (check-equal? '("o1.fit" "o2.fit") (files (of "o1.fit")))
  (activities/store:prefer-source! "Beta"))

(test "a deleted activity stays away from what is not asked for by name, with whatever matches it"
  (import! "gone-1.fit" (made 'running 140000 1000 "Watch" (along 3)))
  (import! "gone-2.fit" (made 'running 140000 1000 "Phone" (along 3)))
  (activities/store:delete! (of "gone-1.fit"))
  (check-equal? #f (of "gone-1.fit"))
  (check-equal? 'deleted (activities/store:outcome-status
                           (activities/store:import-bytes! "gone-1.fit" (call-with-port (open-file-input-port (path "gone-1.fit")) get-bytevector-all))))
  (let ([count (length (activities/store:activities))])
    (file! "gone-3.fit" (made 'running 140005 990 "Service" (along 3)))
    (let ([o (activities/store:import-bytes! "gone-3.fit" (call-with-port (open-file-input-port (path "gone-3.fit")) get-bytevector-all))])
      (check-equal? (list 'deleted '() 1) (list (activities/store:outcome-status o) (activities/store:outcome-activities o) (length (activities/store:outcome-recordings o)))))
    (check-equal? count (length (activities/store:activities))))
  (check-equal? 'added (activities/store:outcome-status (activities/store:import-file! (path "gone-1.fit"))))
  (check-equal? '("gone-1.fit") (files (of "gone-1.fit")))
  (check-equal? 'added (activities/store:outcome-status (activities/store:import-file! (path "gone-3.fit"))))
  (check-equal? '("gone-1.fit" "gone-3.fit") (sorted (files (of "gone-3.fit")))))

(test "bytes are imported as a file is, gzipped or not"
  (file! "bytes.lst" (made 'rowing 150000 100 #f))
  (let* ([plain (call-with-port (open-file-input-port (path "bytes.lst")) get-bytevector-all)]
         [zipped (begin (parameterize ([compress-format 'gzip])
                          (call-with-port (open-file-output-port (path "z.gz") (file-options no-fail compressed))
                            (lambda (p) (put-bytevector p plain))))
                        (call-with-port (open-file-input-port (path "z.gz")) get-bytevector-all))])
    (let ([o (activities/store:import-bytes! "up/bytes.lst.gz" zipped)])
      (check-equal? '(added "bytes.lst.gz") (list (activities/store:outcome-status o) (activities/store:activity-file (car (activities/store:outcome-activities o))))))
    (check-equal? 'known (activities/store:outcome-status (activities/store:import-bytes! "bytes.lst" plain))))
  (check-equal? 'unread (activities/store:outcome-status (activities/store:import-bytes! "a.xyz" (make-bytevector 3 0))))
  (check-equal? 'unread (activities/store:outcome-status (activities/store:import-bytes! "a.lst.gz" (bytevector #x1f #x8b 1 2 3)))))

(test "what a source says of a recording is shown unless the user named the activity, and replaced when said again"
  (let* ([o (import! "named.fit" (cons '(name . "Of the file") (made 'running 160000 100 "Watch")))]
         [rid (car (activities/store:outcome-recordings o))])
    (define (a) (of "named.fit"))
    (define (given) (activities/store:recording-given (recording (a) "named.fit")))
    (check-equal? "Of the file" (activities/store:activity-name (a)))
    (check-equal? (list (id (a))) (changed-by (lambda () (activities/store:set-given! rid "Service" "Its title" "Its words" '(("Training effect" . "3.2"))))))
    (check-equal? "Its title" (activities/store:activity-name (a)))
    (check-equal? #f (activities/store:activity-notes (a)))
    (check-equal? '() (changed-by (lambda () (activities/store:set-given! rid "Service" "Its title" "Its words" '(("Training effect" . "3.2"))))))
    (activities/store:rename! (a) "Mine")
    (activities/store:set-given! rid "Service" "Another title" #f '())
    (check-equal? "Mine" (activities/store:activity-name (a)))
    (check-equal? '((giver . "Service") (title . "Another title") (description . #f) (figures)) (given))
    (activities/store:rename! (a) #f)
    (check-equal? "Another title" (activities/store:activity-name (a)))))

(test "an activity keeps its title when a recording with another joins it"
  (import! "titled.lst" (cons '(name . "Snow") (made 'running 170000 1000 "Old app" (along 3))))
  (let* ([o (import! "joining.fit" (made 'running 170000 1000 "Watch" (along 3) '(heart-rate . 140)))]
         [rid (car (activities/store:outcome-recordings o))])
    (activities/store:set-given! rid "Service" "Town Running" #f '())
    (check-equal? '("joining.fit" "titled.lst") (files (of "titled.lst")))
    (check-equal? "Snow" (activities/store:activity-name (of "titled.lst")))
    (activities/store:split! (of "titled.lst") rid)
    (check-equal? '("Snow" "Town Running") (map (lambda (name) (activities/store:activity-name (of name))) '("titled.lst" "joining.fit")))))

(define (write-expected!)
  (call-with-output-file (path "expected")
    (lambda (p) (write (list (grouping) (activities/store:source-order)
                         (map (lambda (a) (list (id a) (activities/store:activity-name a) (activities/store:activity-notes a)))
                           (activities/store:activities))) p))
    'replace))

(test "all of it holds after a restart, reading every file again and importing again"
  (write-expected!)
  (let-values ([(status errors) (test-runner:run-file "matching/again.ss" (getenv "HOME"))])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "the same files in any order make the same activities"
  (let ([run (lambda (name order)
               (let ([home (path name)])
                 (unless (file-directory? home) (mkdir home))
                 (call-with-output-file (string-append home "/order") (lambda (p) (write order p)) 'replace)
                 (let-values ([(status errors) (test-runner:run-file "matching/order.ss" home)])
                   (check-equal? "" errors)
                   (check-equal? 0 status))
                 (call-with-input-file (string-append home "/grouping") read)))]
        [n (lambda (k) (iota k))])
    (let ([first (run "order-1" '(0 1 2 3 4 5 6 7 8 9))])
      (check (> (length first) 1))
      (for-each (lambda (name order) (check-equal? first (run name order)))
        '("order-2" "order-3" "order-4")
        '((9 8 7 6 5 4 3 2 1 0) (3 7 0 9 5 1 8 2 6 4) (6 2 4 8 0 5 9 1 7 3))))))
