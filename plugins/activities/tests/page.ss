#!tuna
(import (tuna) (test) (test-runner) (test-user) (activities) (activities store) (activities importing) (activities text) (activities list) (activities page) (activities-test files) (activities-test shown) (activities reading)
        (buffers) (views) (layout) (layout-split) (options) (tables) (echo-area) (status-line) (minibuffer) (completion) (command-picker) (transient) (hooks))

(define at activities-test/shown:at)
(define texts activities-test/shown:texts)
(define heading activities-test/shown:heading)
(define host activities-test/shown:host)
(define (day n) (* n 86400))

;; What NAME of the page's component is after each of KEYS, pressed in order.
(define (after-each keys name)
  (let loop ([keys keys] [out '()])
    (if (null? keys)
        (reverse out)
        (begin (test-user:press! (car keys)) (loop (cdr keys) (cons (host name) out))))))

(putenv "TZ" "UTC")
(activities-test/files:register! 1)

(define run (activities-test/shown:import! "run.lst" (activities-test/shown:run (at 8) 4000)))
(define twin (activities-test/shown:import! "twin.lst" `((name . "Twin") (sport . running) (start . ,(at 10)) (figures (elapsed-time . 4000) (distance . 12000)))))
(define ride
  (activities-test/shown:import! "ride.lst"
    (let ([times (iota 1801)])
      `((name . "Hard <i>ride</i>") (sport . virtual-cycling) (start . ,(+ (at 8) (day 1)))
        (figures (energy . 4184000))
        (series (time . ,(list->vector times)) (distance . ,(list->vector (map (lambda (t) (* 10 t)) times)))
                (power . ,(list->vector (map (lambda (t) (if (< t 900) 100 300)) times))))
        (laps ((start . 0) (elapsed-time . 900)) ((start . 900)))))))
(define weights (activities-test/shown:import! "weights.lst" `((name . "Weights") (sport . strength) (start . ,(+ (at 8) (day 2))) (figures (elapsed-time . 2700)))))
(define alone (activities-test/shown:import! "alone.lst" `((name . "Alone") (sport . running) (start . ,(+ (at 8) (day 3))) (series (time . #(0)) (heart-rate . #(99))))))

(define (figure-text class) (let ([e (activities-test/shown:element class)]) (and e (test-user:element-text e))))

(define (shown! name) (activities-test/shown:wait-for (lambda () (let ([h (heading)]) (and h (string=? name (substring h 0 (min (string-length h) (string-length name)))))))))

(activities-test/shown:show-list! 5)

(test "RET shows the activity at point on a page of its own, and q goes back to the list and closes it"
  (test-user:press! "M-> C-p")
  (check-equal? "Twin" (activities-test/shown:row-at-point))
  (test-user:press! "n RET")
  (shown! "Morning run")
  (check-equal? "*Morning run, 15 Nov 2023*" (buffers:name (activities-test/shown:page)))
  (test-user:press! "q")
  (check-equal? #f (activities-test/shown:page))
  (check-equal? #f (activities/page:buffer (activities/store:activity-id run)))
  (check-equal? "Morning run" (activities-test/shown:row-at-point)))

(test "a click on a row shows its activity"
  (test-user:click-element! (car (reverse (activities-test/shown:row-elements))))
  (shown! "Morning run"))

(define (lap-rows) (filter (lambda (r) (test-user:element-attribute r "aria-current")) (test-user:elements-with (test-user:screen) "data-lap")))

(define (series) (filter values (map (lambda (e) (test-user:element-attribute e "data-series")) (activities-test/shown:elements "activities-graph"))))

(define (starts? text start) (and (>= (string-length text) (string-length start)) (string=? start (substring text 0 (string-length start)))))

(define (holds? text part)
  (let loop ([i 0]) (and (<= (+ i (string-length part)) (string-length text)) (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1))))))

(define (source-text) (test-user:element-text (activities-test/shown:element "activities-source")))

(test "the page tells the figures, the graphs, the laps and where it all comes from"
  (check-equal? "Distance12.00kmMoving1:06:30Pace5:33/kmClimb274mHeart rate150bpm" (figure-text "activities-figures"))
  (check-equal? "Elapsed1:11:40with 1 pauseDescent237m" (figure-text "activities-facts"))
  (check-equal? '("speed" "heart-rate" "altitude") (series))
  (check-equal? '("5:33" "150" "140") (texts "activities-resting"))
  (check-equal? "LapsLapDistanceTimePaceClimbHeart16.00 km33:105:33 /km117 m15026.00 km33:205:33 /km154 m150" (figure-text "activities-laps"))
  (for-each (lambda (part) (check (holds? (source-text) part)))
    '("LST, 25 kB, kept as it came" "Made-up Watch" "401 samples, one every 10 s: position, altitude, heart rate, distance, speed" "throughout"
      "worked out from the elevation, since the file tells none" "from the file"))
  (check (pair? (test-user:elements-with (activities-test/shown:element "activities-map") "tracks"))))

(define (first-line) (let ([line (find (lambda (e) (equal? "activities-line" (test-user:element-attribute e "class"))) (test-user:elements-with (test-user:screen) "d"))]) (test-user:element-attribute line "d")))

(test "t draws the graphs over time, where the pause is told, and a click on the choice over distance again"
  (check-equal? "distance" (host "axis"))
  (check-equal? '() (texts "activities-break-text"))
  (let ([before (first-line)])
    (test-user:press! "t")
    (check-equal? "time" (host "axis"))
    (check-equal? '("5:10") (texts "activities-break-text"))
    (check (not (string=? before (first-line))))
    (test-user:click-element! (activities-test/shown:part "along:distance"))
    (check-equal? "distance" (host "axis"))
    (check-equal? before (first-line))))

(test "c colours the track by each graph in turn and then in one colour, and a graph's sign by its own"
  (check-equal? #f (host "tint"))
  (check-equal? '("speed" "heart-rate" "altitude" #f) (after-each '("c" "c" "c" "c") "tint"))
  (test-user:click-element! (activities-test/shown:part "tint:altitude"))
  (check-equal? "altitude" (host "tint"))
  (test-user:click-element! (activities-test/shown:part "tint:altitude"))
  (check-equal? #f (host "tint")))

(test "n and p mark laps, a click marks one or clears it, and C-g clears it"
  (check-equal? '("0" "1" "1" "0") (after-each '("n" "n" "n" "p") "lap"))
  (check-equal? 1 (length (lap-rows)))
  (test-user:press! "C-g")
  (check-equal? #f (host "lap"))
  (test-user:click-element! (activities-test/shown:part "lap:1"))
  (check-equal? "1" (host "lap"))
  (test-user:click-element! (activities-test/shown:part "lap:1"))
  (check-equal? #f (host "lap")))

(test "the arrows move the cursor by a two-hundredth of the whole, and C-g takes it away"
  (check-equal? '("2" "4" "2") (after-each '("<right>" "<right>" "<left>") "at"))
  (test-user:press! "C-g <left>")
  (check-equal? "398" (host "at"))
  (test-user:press! "C-g")
  (check-equal? #f (host "at")))

(test "r names the activity on its page, in the buffer's name and in the list"
  (test-user:press! "r")
  (test-user:type! "By the river")
  (test-user:press! "RET")
  (shown! "By the river")
  (activities-test/shown:wait-for (lambda () (string=? "*By the river, 15 Nov 2023*" (buffers:name (activities-test/shown:page)))))
  (test-user:press! "q")
  (check-equal? "By the river" (activities-test/shown:row-at-point))
  (test-user:press! "RET")
  (shown! "By the river"))

(define (notes) (texts "activities-note-text"))

(define (written!)
  (activities-test/shown:wait-for (lambda () (not (activities/page:writing? (activities-test/shown:page))))))

(define (kept-notes) (activities/store:activity-notes (activities/store:activity (activities/store:activity-id run))))

(test "N writes notes where they stand, in which letters are text, and C-c C-c keeps them"
  (check-equal? '("N writes a note.") (texts "activities-none"))
  (test-user:press! "N")
  (test-user:type! "Wind & rain, tail <b>first</b>")
  (test-user:press! "RET")
  (test-user:type! "np")
  (check-equal? #f (kept-notes))
  (check (activities/page:writing? (activities-test/shown:page)))
  (test-user:press! "C-c C-c")
  (written!)
  (check-equal? "Wind & rain, tail <b>first</b>\nnp" (kept-notes))
  (check (buffers:read-only? (activities-test/shown:page)))
  (check-equal? 1 (length (notes))))

(test "C-c C-k puts back the notes from before, and a click takes them up"
  (test-user:click-element! (activities-test/shown:part "notes"))
  (test-user:type! " more")
  (test-user:press! "C-c C-k")
  (check-equal? '("Wind & rain, tail <b>first</b>np") (notes))
  (check-equal? "Wind & rain, tail <b>first</b>\nnp" (kept-notes)))

(test "notes taken out are none"
  (test-user:press! "N C-a C-k DEL C-a C-k C-c C-c")
  (written!)
  (check-equal? #f (kept-notes))
  (check-equal? '("N writes a note.") (texts "activities-none")))

(test "what changes meanwhile leaves the notes being written"
  (test-user:press! "N")
  (test-user:type! "half")
  (activities/store:rename! (activities/page:activity (activities-test/shown:page)) "Renamed meanwhile")
  (shown! "Renamed meanwhile")
  (check-equal? '("half") (notes))
  (test-user:press! "C-c C-k"))

(test "M-n and M-p show the next activities of the list, keep the axis, and close the one before"
  (test-user:press! "t M-p")
  (shown! "Twin")
  (check-equal? #f (activities/page:buffer (activities/store:activity-id run)))
  (test-user:press! "M-p")
  (shown! "Hard <i>ride</i>")
  (check-equal? "time" (host "axis"))
  (test-user:press! "M-n M-n")
  (shown! "Renamed meanwhile")
  (test-user:press! "M-n")
  (check-equal? "No next activity" (activities-test/shown:message))
  (test-user:press! "t C-u 2 M-p q")
  (check-equal? "Hard <i>ride</i>" (activities-test/shown:row-at-point)))

(test "a ride with power is judged by it, and on a virtual course has a map without ground"
  (test-user:press! "RET")
  (shown! "Hard <i>ride</i>")
  (check-equal? "Time30:00Power200WWeighted power252WDistance18.00kmSpeed36.0km/h" (figure-text "activities-figures"))
  (check-equal? '("power" "speed") (series))
  (check (holds? (figure-text "activities-laps") "100 W"))
  (test-user:press! "q"))

(test "an activity without samples shows its figures, and one with a single sample no way along"
  (test-user:press! "M-< RET")
  (shown! "Alone")
  (check-equal? '("heart-rate") (series))
  (check-equal? "time" (host "axis"))
  (check-equal? '("This activity has no distance" "This activity has no map")
    (map condition-message (test-runner:reports-during (lambda () (test-user:press! "t c")) 2)))
  (test-user:press! "M-n")
  (shown! "Weights")
  (check-equal? "Time45:00" (figure-text "activities-figures"))
  (check-equal? '() (series))
  (check (holds? (source-text) "no samples"))
  (test-user:press! "<right> q"))

(test "from an activity the list's filter no longer keeps, M-n says so"
  (test-user:press! "/")
  (test-user:type! "twin")
  (test-user:press! "RET RET")
  (shown! "Twin")
  (test-user:press! "r C-a C-k")
  (test-user:type! "Alias")
  (test-user:press! "RET")
  (shown! "Alias")
  (activities-test/shown:wait-for (lambda () (not (activities/list:shows? (activities/store:activity-id twin)))))
  (test-user:press! "M-n")
  (check-equal? "The list's filter leaves this activity out" (activities-test/shown:message))
  (test-user:press! "r C-a C-k RET")
  (shown! "Twin")
  (test-user:press! "q c"))

;; How long the bar of each lap's pace is, as a share of the longest.
(define (bars)
  (let ([start "--activities-share:"])
    (filter values
      (map (lambda (e) (let ([style (test-user:element-attribute e "style")]) (and style (string->number (substring style (string-length start) (string-length style))))))
        (activities-test/shown:elements "activities-judged")))))

(define plain
  (activities-test/shown:import! "plain.lst"
    `((name . "Plain") (sport . running) (start . ,(+ (at 8) (day 40)))
      (series (time . ,(list->vector (iota 1301))) (distance . ,(list->vector (map (lambda (t) (* 3 t)) (iota 1301))))))))

(test "where a file tells no laps, its kilometres or miles are counted, and units change on the page"
  (activities-test/shown:wait-for (lambda () (= 6 (length (activities-test/shown:row-elements)))))
  (test-user:press! "M-< RET")
  (shown! "Plain")
  (check (starts? (figure-text "activities-laps") "KilometresKilometreDistanceTimePace11.00 km5:33"))
  (check-equal? 4 (activities/page:lap-count (activities-test/shown:page)))
  (check-equal? '(#t #t #t #t) (map (lambda (share) (> share 0.9)) (bars)))
  (call-as-owner '(repl) (lambda () (options:set! activities/text:units 'imperial)))
  (activities-test/shown:wait-for (lambda () (starts? (figure-text "activities-laps") "MilesMileDistanceTimePace11.00 mi8:56")))
  (call-as-owner '(repl) (lambda () (options:set! activities/text:units 'metric)))
  (activities-test/shown:wait-for (lambda () (starts? (figure-text "activities-laps") "Kilometres"))))

(define (lap-count) (activities/page:lap-count (activities-test/shown:page)))

;; The headings are drawn from the option at once, so only the laps tell
;; that the page has read its samples in the units set.
(define (read-in! units)
  (activities-test/shown:wait-for (lambda () (= (if (eq? units 'metric) 4 3) (lap-count)))))

(define (units! units) (call-as-owner '(repl) (lambda () (options:set! activities/text:units units))))

(test "one change after another has a page read its samples one time after another, and ends at the last"
  (let-values ([(reads most)
                (activities-test/shown:calls-during activities/store:samples
                  (lambda ()
                    (for-each (lambda (units) (units! units) (test-user:settle)) '(imperial metric imperial metric imperial))
                    (read-in! 'imperial)
                    (units! 'metric)
                    (read-in! 'metric)))])
    (check-equal? 1 most)))

(test "units changed while a page reads its samples have it read them again"
  (let ([mutex (make-mutex)] [opened (make-condition)] [calls 0] [open? #f])
    (define (holding next . arguments)
      (let-values ([results (apply next arguments)])
        (with-mutex mutex
          (set! calls (+ calls 1))
          (let wait () (unless open? (condition-wait opened mutex) (wait))))
        (apply values results)))
    (advice-add! activities/reading:work-out holding)
    (units! 'imperial)
    (test-runner:wait-until (lambda () (= calls 1)))
    (units! 'metric)
    (with-mutex mutex (set! open? #t) (condition-broadcast opened))
    (test-runner:wait-until (lambda () (= calls 2)))
    (read-in! 'metric)
    (advice-remove! activities/reading:work-out holding)))

(test "two views of one activity show the same lap, each on its own map"
  (test-user:press! "C-x 2 n")
  (let ([hosts (test-user:elements-with (test-user:screen) "src")])
    (check-equal? '("0" "0") (map (lambda (e) (test-user:element-attribute e "lap")) hosts))
    (check (not (equal? (test-user:element-attribute (car hosts) "id") (test-user:element-attribute (cadr hosts) "id")))))
  (test-user:press! "C-x 1"))

(test "an activity deleted while its page shows takes the page with it"
  (test-user:press! "d y")
  (activities-test/shown:wait-for (lambda () (not (activities-test/shown:page))))
  (activities-test/shown:wait-for (lambda () (= 5 (length (activities-test/shown:row-elements))))))

(test "? opens the page's menu, whose keys change what it shows"
  (test-user:press! "M-> C-p n RET")
  (shown! "Renamed meanwhile")
  (test-user:press! "?")
  (check-equal? '("Show" "Map" "Activity" "Recordings" "Import") (texts "transient-heading"))
  (test-user:press! "t c n")
  (check-equal? '("time" "speed" "0") (map host '("axis" "tint" "lap")))
  (test-user:press! "ESC q"))

(test "o shows an activity in another view and selects it, and C-o leaves the list selected"
  (test-user:press! "C-o")
  (activities-test/shown:wait-for activities-test/shown:page)
  (check (eq? (activities/list:buffer) (views:buffer (layout:selected-view))))
  (test-user:press! "o")
  (activities-test/shown:wait-for (lambda () (eq? (activities-test/shown:page) (views:buffer (layout:selected-view))))))

(define (recordings-text) (figure-text "activities-recordings"))

(define (recording-id name)
  (activities/store:recording-id
    (find (lambda (r) (string=? name (activities/store:recording-file r))) (activities/store:recordings (activities/page:activity (activities-test/shown:page))))))

(define (click! part) (test-user:click-element! (activities-test/shown:part part)))

(define (recordings-shown! n)
  (activities-test/shown:wait-for (lambda () (= n (length (activities/store:activity-recording-ids (activities/page:activity (activities-test/shown:page))))))))

(define computer
  (activities-test/shown:import! "computer.lst"
    `((sport . cycling) (start . ,(+ (at 8) (day 60))) (device . "Computer")
      (series (time . ,(list->vector (iota 601))) (distance . ,(list->vector (map (lambda (t) (* 8 t)) (iota 601))))
              (power . ,(make-vector 601 200))))))

(define (import-watch!)
  (activities-test/shown:import! "watch.lst"
    `((sport . cycling) (start . ,(+ (at 8) (day 60) 2)) (device . "Watch") (name . "From the wrist")
      (series (time . ,(list->vector (iota 601))) (heart-rate . ,(make-vector 601 140))))))

(test "a workout of one recording is quiet; a second one shows both, with what each lends"
  (test-user:press! "q C-x 1")
  (activities-test/shown:wait-for (lambda () (exists (lambda (name) (string=? name "Morning ride")) (activities-test/shown:names))))
  (test-user:press! "M-< RET")
  (shown! "Morning ride")
  (check-equal? #f (activities-test/shown:element "activities-recordings"))
  (check-equal? #f (activities-test/shown:element "activities-made"))
  (import-watch!)
  (activities-test/shown:wait-for (lambda () (activities-test/shown:element "activities-recordings")))
  (check (holds? (figure-text "activities-made") "From 2 recordings: heart rate from Watch."))
  (for-each (lambda (part) (check (holds? (recordings-text) part)))
    '("ComputerMain" "computer.lst" "watch.lst" "Lends heart rate" "Holds distance, speed and power" "140 bpm"))
  (check (holds? (test-user:element-text (activities-test/shown:element "activities-graphs")) "from Watch")))

(test "S puts the source chosen first, and No order clears it"
  (click! "sources")
  (test-user:type! "Watch")
  (test-user:press! "RET")
  (activities-test/shown:wait-for (lambda () (holds? (recordings-text) "WatchMain")))
  (check-equal? '("Watch") (activities/store:source-order))
  (test-user:press! "S")
  (test-user:type! "No order")
  (test-user:press! "RET")
  (activities-test/shown:wait-for (lambda () (holds? (recordings-text) "ComputerMain")))
  (check-equal? '() (activities/store:source-order)))

(test "m, u and j choose the main recording, split one off and join it again, as the page's buttons do"
  (click! (format "main:~a" (recording-id "watch.lst")))
  (activities-test/shown:wait-for (lambda () (holds? (recordings-text) "WatchMain")))
  (check (holds? (figure-text "activities-made") "distance and power from Computer"))
  (test-user:press! "m RET")
  (activities-test/shown:wait-for (lambda () (holds? (recordings-text) "ComputerMain")))
  (click! (format "split:~a" (recording-id "watch.lst")))
  (recordings-shown! 1)
  (activities-test/shown:wait-for (lambda () (not (activities-test/shown:element "activities-recordings"))))
  (test-user:press! "j RET")
  (recordings-shown! 2)
  (activities-test/shown:wait-for (lambda () (activities-test/shown:element "activities-recordings")))
  (test-user:press! "u")
  (test-user:type! "Watch")
  (test-user:press! "RET")
  (recordings-shown! 1)
  (click! "join")
  (test-user:press! "RET")
  (recordings-shown! 2))

(test "what a recording's source says of it is shown, said to be whose"
  (activities/store:set-given! (recording-id "watch.lst") "Service" "Its title" "A long\ndescription" '(("Training effect" . "3.2")))
  (activities-test/shown:wait-for (lambda () (activities-test/shown:element "activities-given")))
  (check-equal? "From ServiceA long\ndescriptionTraining effect3.2" (figure-text "activities-given"))
  (shown! "Its title"))
