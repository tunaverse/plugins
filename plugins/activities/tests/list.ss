#!tuna
(import (tuna) (test) (test-runner) (test-user) (activities) (activities store) (activities importing) (activities text) (activities list) (activities-test files) (activities-test shown)
        (buffers) (document) (views) (layout) (layout-split) (options) (tables) (kill-ring) (isearch) (echo-area) (status-line) (minibuffer) (completion) (command-picker) (transient))

(define at activities-test/shown:at)
(define names activities-test/shown:names)
(define texts activities-test/shown:texts)
(define run activities-test/shown:run)
(define (day n) (* n 86400))

(putenv "TZ" "UTC")
(activities-test/files:register! 1)

(test "an empty list says how to fill it"
  (test-user:press! "M-x")
  (test-user:type! "activities:show")
  (test-user:press! "RET")
  (activities-test/shown:wait-for (lambda () (equal? '("No activities yet. Press i to import a file, or I a folder.") (texts "activities-note")))))

(define (named name . more) (cons (cons 'name name) more))

(define morning (activities-test/shown:import! "a.lst" (run (at 8) 1200)))
(define long (activities-test/shown:import! "b.lst" (named "Long & <b>slow</b>" '(sport . cycling) (cons 'start (+ (at 12) (day 1))) '(figures (elapsed-time . 7200) (distance . 40000)))))
(define december (activities-test/shown:import! "c.lst" (named "Weights" '(sport . strength) (cons 'start (+ (at 18) (day 30))) '(figures (elapsed-time . 2700) (average-heart-rate . 104)))))
(define later (activities-test/shown:import! "d.lst" (named "The same run" '(sport . running) (cons 'start (at 10)) '(figures (elapsed-time . 1500) (distance . 3500)))))
(define long-again (activities-test/shown:import! "e.lst" (named "Long again" '(sport . cycling) (cons 'start (+ (at 12) (day 1) 5)) '(figures (elapsed-time . 7200)))))

(define (row name)
  (let ([r (find (lambda (r) (equal? name (activities-test/shown:text (car (test-user:elements r "activities-title"))))) (activities-test/shown:row-elements))])
    (map (lambda (class) (activities-test/shown:text (car (test-user:elements r class))))
      '("activities-date" "activities-sport" "activities-distance" "activities-time" "activities-pace" "activities-climb" "activities-heart"))))

(test "activities show newest first under their months, each with its figures"
  (activities-test/shown:wait-for (lambda () (and (= 4 (length (names))) (pair? (texts "activities-tag")))))
  (check-equal? '("Weights" "Long & <b>slow</b>" "The same run" "Morning run") (names))
  (check-equal? '("December 2023" "November 2023") (texts "ui-list-heading"))
  (check-equal? '("Thu 16" "Ride" "40.00 km" "2:00:00" "20.0 km/h" "" "") (row "Long & <b>slow</b>"))
  (check-equal? '("Fri 15" "Strength" "" "45:00" "" "" "104") (row "Weights"))
  (check-equal? '("Wed 15" "Run" "3.60 km" "19:50" "5:33 /km" "67" "150") (row "Morning run")))

(test "a name nobody gave is marked, and so is a workout of several recordings"
  (check-equal? '(#f #f #f "true") (map (lambda (r) (test-user:element-attribute (car (test-user:elements r "activities-name")) "data-made")) (activities-test/shown:row-elements)))
  (check-equal? '("2 recordings") (texts "activities-tag")))

(test "a route is drawn where there is one"
  (activities-test/shown:wait-for
    (lambda ()
      (equal? '(#f #f #f #t) (map (lambda (r) (pair? (test-user:elements-with r "viewBox"))) (activities-test/shown:row-elements))))))

(test "units show at once when they change"
  (call-as-owner '(repl) (lambda () (options:set! activities/text:units 'imperial)))
  (test-user:settle)
  (check-equal? '("Wed 15" "Run" "2.24 mi" "19:50" "8:56 /mi" "220" "150") (row "Morning run"))
  (check (member "Distance, mi" (texts "activities-distance")))
  (call-as-owner '(repl) (lambda () (options:set! activities/text:units 'metric)))
  (test-user:settle))

(define (heading-text) (map test-user:element-text (filter (lambda (e) (test-user:element-attribute e "aria-sort")) (test-user:elements-with (test-user:screen) "aria-sort"))))

(test "a key sorts by a column, the same key again reverses it, and only dates have months"
  (test-user:press! "s l")
  (check-equal? '("Long & <b>slow</b>" "Morning run" "The same run" "Weights") (names))
  (check-equal? '() (texts "ui-list-heading"))
  (check-equal? "15 Nov 2023" (car (row "Morning run")))
  (check-equal? "Long & <b>slow</b>" (activities-test/shown:row-at-point))
  (test-user:press! "s l")
  (check-equal? '("The same run" "Morning run" "Long & <b>slow</b>" "Weights") (names))
  (test-user:press! "R")
  (check-equal? '("Long & <b>slow</b>" "Morning run" "The same run" "Weights") (names)))

(test "each column sorts, words from the first and figures from the largest"
  (for-each
    (lambda (key first) (test-user:press! key) (check-equal? first (car (names))))
    '("s n" "s t" "s m" "s p" "s c" "s h" "s d")
    '("Long & <b>slow</b>" "Long & <b>slow</b>" "Long & <b>slow</b>" "Long & <b>slow</b>" "Morning run" "Morning run" "Weights")))

(test "a click on a heading sorts by it, and again reverses it"
  (test-user:click-element! (activities-test/shown:part "name"))
  (check-equal? '("Name↑") (heading-text))
  (check-equal? '("Long & <b>slow</b>" "Morning run" "The same run" "Weights") (names))
  (test-user:click-element! (activities-test/shown:part "name"))
  (check-equal? '("Name↓") (heading-text))
  (check-equal? "Weights" (car (names)))
  (test-user:click-element! (activities-test/shown:part "date")))

(test "the filter takes text, keeps what holds every word, and C-g puts back the one before"
  (test-user:press! "/")
  (test-user:type! "run nov")
  (check-equal? '("The same run" "Morning run") (names))
  (check-equal? '("run nov") (texts "activities-filter-text"))
  (test-user:press! "RET n")
  (check-equal? "Morning run" (activities-test/shown:row-at-point))
  (test-user:press! "/")
  (test-user:type! " zz")
  (check-equal? '("No activity matches") (texts "activities-note"))
  (test-user:press! "C-g")
  (check-equal? '("The same run" "Morning run") (names))
  (test-user:press! "c")
  (check-equal? 4 (length (names)))
  (check-equal? '() (texts "activities-filter")))

(test "a click takes the filter up again, and its mark clears it"
  (test-user:press! "/")
  (test-user:type! "weights")
  (test-user:press! "RET")
  (test-user:click-element! (activities-test/shown:part "edit"))
  (test-user:type! "x")
  (check-equal? '() (names))
  (test-user:press! "DEL RET")
  (check-equal? '("Weights") (names))
  (test-user:click-element! (activities-test/shown:part "clear"))
  (check-equal? 4 (length (names))))

(test "rows are copied as columns, and searched"
  (test-user:press! "M-< n C-SPC n M-w")
  (check-equal? "Thu 16\tRide\tLong & <b>slow</b>\t40.00\t2:00:00\t20.0 km/h\t\t\n" (kill-ring:text (kill-ring:current)))
  (test-user:press! "M-<")
  (test-user:press! "C-s")
  (test-user:type! "Morning")
  (test-user:press! "RET")
  (check-equal? "Morning run" (activities-test/shown:row-at-point)))

(test "an import leaves point in its row, and shows the new one"
  (activities-test/shown:import! "e.lst" (named "Newest" '(sport . yoga) (cons 'start (+ (at 8) (day 60))) '(figures (elapsed-time . 600))))
  (activities-test/shown:wait-for (lambda () (= 5 (length (names)))))
  (check-equal? "Newest" (car (names)))
  (check-equal? "Morning run" (activities-test/shown:row-at-point)))

(test "r renames the activity at point, and an empty name gives back the file's"
  (test-user:press! "M-< r")
  (test-user:type! " of all")
  (test-user:press! "RET")
  (activities-test/shown:wait-for (lambda () (equal? "Newest of all" (car (names)))))
  (test-user:press! "r C-a C-k RET")
  (activities-test/shown:wait-for (lambda () (equal? "Newest" (car (names))))))

(test "d asks, and deletes only on yes"
  (test-user:press! "d n")
  (check-equal? 5 (length (names)))
  (test-user:press! "d y")
  (activities-test/shown:wait-for (lambda () (= 4 (length (names)))))
  (check-equal? "Weights" (activities-test/shown:row-at-point))
  (check-equal? "Deleted Newest, 14 Jan 2024" (activities-test/shown:message)))

(define (entry key)
  (let ([e (find (lambda (e) (let ([k (test-user:elements e "transient-key")]) (and (pair? k) (equal? key (test-user:element-text (car k))))))
             (activities-test/shown:elements "transient-entry"))])
    (and e (test-user:element-text e))))

(test "? opens a menu that shows how the list is sorted and changes it"
  (test-user:press! "?")
  (check-equal? "s Sort by (date)" (entry "s"))
  (test-user:press! "s")
  (check-equal? "s Sort by (sport)" (entry "s"))
  (check-equal? "Long & <b>slow</b>" (car (names)))
  (test-user:press! "ESC s d"))

(test "a second M-x activities:show selects the view that shows the list"
  (let ([view (layout:selected-view)])
    (test-user:press! "C-x 2 C-x o")
    (views:set-buffer! (layout:selected-view) (buffers:find "*Messages*"))
    (activities-test/shown:show-list! 4)
    (check (eq? view (layout:selected-view)))
    (test-user:press! "C-x 1")))

(define (import-many! name first)
  (activities-test/files:import-folder!
    (activities-test/files:folder! name (map (lambda (i) (cons (format "~a.lst" i) (list (run (+ (at 0) (day (+ first i))) 600)))) (iota 40)))))

(test "an import has the list read again one time after another, half a second apart"
  (let*-values ([(before) (current-time 'time-monotonic)]
                [(reads most)
                 (activities-test/shown:calls-during activities/store:activities
                   (lambda ()
                     (import-many! "many" 100)
                     (activities-test/shown:wait-for (lambda () (exists (lambda (e) (equal? "44 by date" (test-user:element-text e))) (test-user:elements-with (test-user:screen) "data-segment"))))))]
                [(took) (time-difference (current-time 'time-monotonic) before)])
    (check-equal? 1 most)
    (check (<= reads (+ 3 (* 2 (+ 1 (time-second took))))))))

(test "routes are looked for one time after another"
  (let-values ([(finds most) (activities-test/shown:calls-during activities/store:map-samples
                               (lambda ()
                                 (import-many! "more" 200)
                                 (test-user:press! "M-<")
                                 (activities-test/shown:wait-for
                                   (lambda () (for-all (lambda (r) (pair? (test-user:elements-with r "viewBox"))) (list-head (activities-test/shown:row-elements) 5))))))])
    (check-equal? 1 most)))
