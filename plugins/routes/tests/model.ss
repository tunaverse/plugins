#!tuna
(import (tuna) (test) (test-runner) (options) (hooks) (timers) (brouter) (routes model) (routes screen) (routes store) (activities text)
        (routes-test server))

(define server (start-stand-in))
(options:set! brouter:server-address (stand-in-url server))
(options:set! routes/terrain:address (string-append (stand-in-url server) "/terrain/{z}/{x}/{y}.png"))
(options:set! routes/search:address (string-append (stand-in-url server) "/"))

(define (field key alist) (cdr (assq key alist)))
(define (positions) (map (lambda (p) (field 'position p)) (routes/model:points)))
(define (names) (map (lambda (p) (field 'name p)) (routes/model:points)))
(define (kinds) (map (lambda (s) (field 'kind s)) (routes/model:stretches)))
(define (states) (map (lambda (s) (field 'state s)) (routes/model:stretches)))
(define (asked) (stand-in-asked server))
(define (total lengths) (fold-left (lambda (sum entry) (+ sum (cdr entry))) 0.0 lengths))
(define (close? a b) (< (abs (- a b)) 0.001))

(define a '(-105.28 . 40.015))
(define b '(-105.29 . 40.03))
(define c '(-105.27 . 40.008))
(define d '(-105.26 . 40.01))

(test "a plan asks the engine once for each stretch, and its figures add up to its distance"
  (let ([summary (routes/model:plan! (list a b c) 'gravel '((avoid main-roads)))])
    (check-equal? 0 (field 'failed summary))
    (check-equal? 0 (field 'waiting summary))
    (check-equal? (list (list "tuna-gravel-best-any-main-roads" a b) (list "tuna-gravel-best-any-main-roads" b c))
      (list-sort (lambda (x y) (< (cdr (cadr x)) (cdr (cadr y)))) (asked)))
    (check (close? (field 'distance summary) (total (field 'surface summary))))
    (check (close? (field 'distance summary) (total (field 'way summary))))
    (check (close? (field 'distance summary) (total (field 'slope summary))))
    (check-equal? '("Gravel" "Paved") (list-sort string<? (map car (field 'surface summary))))
    (check-equal? 15.0 (field 'climb summary))
    (check (> (field 'time summary) 0))))

(test "moving a point asks only for the stretches beside it, and one undo takes it back"
  (routes/model:plan! (list a b c d) 'hiking)
  (asked)
  (let ([before (positions)])
    (routes/model:move-point! 0 '(-105.281 . 40.016))
    (routes/model:wait)
    (check-equal? (list (list "tuna-hiking-best-any-t3" '(-105.281 . 40.016) b)) (asked))
    (check (routes/model:undo!))
    (routes/model:wait)
    (check-equal? before (positions))
    (check-equal? '() (asked))
    (check (routes/model:redo!))
    (check-equal? '(-105.281 . 40.016) (car (positions)))))

(test "each gesture is one undo step"
  (routes/model:plan! (list a b c) 'hiking)
  (let ([start (positions)])
    (define (gesture! thunk)
      (thunk)
      (routes/model:wait)
      (check (routes/model:undo!))
      (check-equal? start (positions))
      (check-equal? '(routed routed) (kinds)))
    (gesture! (lambda () (routes/model:add-point! d)))
    (gesture! (lambda () (routes/model:insert-point! d)))
    (gesture! (lambda () (routes/model:delete-point! 1)))
    (gesture! (lambda () (routes/model:reorder-point! 0 2)))
    (gesture! (lambda () (routes/model:name-point! 0 "Start")))
    (gesture! (lambda () (routes/model:set-straight! 0 #t)))
    (gesture! (lambda () (routes/model:reverse!)))
    (gesture! (lambda () (routes/model:close-loop!)))
    (gesture! (lambda () (routes/model:out-and-back!)))
    (gesture! (lambda () (routes/model:clear!)))
    (gesture! (lambda () (routes/model:set-sport! 'road)))
    (gesture! (lambda () (routes/model:set-preferences! '((surface . paved)))))))

(test "a destination chosen first is one only while it is the only point"
  (routes/model:clear!)
  (routes/model:add-end! b)
  (check-equal? '(#t) (map (lambda (p) (field 'end p)) (routes/model:points)))
  (routes/model:add-point! a)
  (routes/model:reverse!)
  (check-equal? (list b a) (positions))
  (check-equal? '(#f #f) (map (lambda (p) (field 'end p)) (routes/model:points))))

(test "moving a point takes away a name a search or the map gave, and keeps a typed one"
  (routes/model:clear!)
  (routes/model:add-point! a (routes/model:found "Bear Peak"))
  (routes/model:add-point! b "Home")
  (routes/model:add-point! c (routes/model:found "Royal Arch"))
  (routes/model:describe-point! 2 "Royal Arch" "a note")
  (routes/model:add-point! d (routes/model:found "Green Mountain"))
  (routes/model:name-point! 3 "Lunch")
  (check-equal? '("Bear Peak" "Home" "Royal Arch" "Lunch") (names))
  (for-each (lambda (i at) (routes/model:move-point! i (cons (+ (car at) 0.001) (cdr at)))) '(0 1 2 3) (list a b c d))
  (check-equal? '(#f "Home" #f "Lunch") (names))
  (check-equal? "a note" (field 'note (caddr (routes/model:points)))))

(test "a mark stands where the route meets its way within 100 m, and farther off a tail joins the two"
  (let* ([near '(-105.28 . 40.0153)]
         [far '(-105.28 . 40.017)]
         [mark (lambda (kind position)
                 (call-with-values
                   (lambda ()
                     (routes/screen:point-mark (list (list (cons 'position position) (cons 'far #f))
                                                     (list (cons 'position b) (cons 'far #f)))
                       (list (list (cons 'kind kind) (cons 'state 'done) (cons 'line (list a b))))
                       0))
                   list))])
    (check-equal? (list a #f) (mark 'routed near))
    (check-equal? (list far a) (mark 'routed far))
    ;; A straight stretch starts at the point itself.
    (check-equal? (list near #f) (mark 'straight near))))

(test "a loop's start moves without working anything out again"
  (routes/model:plan! (list a b c) 'hiking)
  (routes/model:close-loop!)
  (routes/model:wait)
  (asked)
  (routes/model:set-start! 1)
  (routes/model:wait)
  (check-equal? (list b c a b) (positions))
  (check-equal? '() (asked)))

(test "an answer for a stretch that has changed since is dropped"
  (define e '(-105.25 . 40.02))
  (define f '(-105.24 . 40.03))
  (define g '(-105.23 . 40.04))
  (routes/model:plan! (list a b) 'hiking)
  (asked)
  (stand-in-hold! server)
  (routes/model:move-point! 1 f)
  (test-runner:wait-until (lambda () (pair? (asked))))
  (routes/model:move-point! 1 g)
  (stand-in-release! server)
  (routes/model:wait)
  (let ([line (field 'line (car (routes/model:stretches)))])
    (check-equal? (list a g) (list (car line) (car (reverse line))))))

(test "a point in a lake is said to be far from any way, has not moved, and can be moved to the nearest or gone straight to"
  (define lake '(6.55 . 46.45))
  (let ([summary (routes/model:plan! (list a b lake) 'hiking)])
    (check-equal? 1 (field 'failed summary))
    (check-equal? lake (caddr (positions)))
    (let ([point (caddr (routes/model:points))])
      (check (> (field 'far point) 700))
      (check-equal? '(6.56 . 46.45) (field 'nearest point)))
    (check-equal? '(far) (map (lambda (w) (field 'kind w)) (field 'warnings summary))))
  (routes/model:set-straight! 1 #t)
  (routes/model:wait)
  (check-equal? '(done done) (states))
  (routes/model:undo!)
  (routes/model:snap-point! 2)
  (routes/model:wait)
  (check-equal? '(done done) (states)))

(test "a stretch with no way takes none of the profile, whose axis then ends at the route's distance"
  (define lake '(6.55 . 46.45))
  (let* ([summary (routes/model:plan! (list a b lake) 'hiking)]
         [points (field 'points summary)]
         [line (routes/screen:make-route-line 'slope (routes/model:profile) points (routes/model:stretches))]
         [picture (routes/screen:profile-picture line points)])
    (check-equal? 1 (field 'failed summary))
    (check (close? (field 'distance summary) (routes/screen:line-total line)))
    (check-equal? '("failed") (map car (routes/screen:picture-gaps picture)))
    (check-equal? '(0 1) (map car (routes/screen:picture-stops picture))))
  (check (not (string=? "New route" (field 'title (routes/model:plan! (list a lake) 'hiking))))))

(test "every point of a run off any way is found, the route's last one too"
  (routes/model:plan! (list a '(6.55 . 46.45) '(6.55 . 46.451)) 'hiking)
  (check-equal? '(#f #t #t) (map (lambda (p) (and (field 'far p) #t)) (routes/model:points))))

(test "the points off any way move to the nearest ways in one gesture"
  (routes/model:plan! (list a '(6.55 . 46.45) b '(6.55 . 46.451)) 'hiking)
  (let ([before (positions)])
    (routes/model:snap-points!)
    (routes/model:wait)
    (check-equal? '(done done done) (states))
    (routes/model:undo!)
    (check-equal? before (positions))))

(test "a straight stretch has the heights of the ground, a climb and a time"
  (routes/model:plan! (list '(8.02 . 46.67) '(8.0 . 46.675)) 'hand)
  (let ([figures (routes/model:figures)])
    (check-equal? '(straight) (kinds))
    (check-equal? 1234.5 (field 'highest figures))
    (check-equal? 0.0 (field 'climb figures))
    (check (> (field 'time figures) 0))))

(test "a route saved is opened as it was, with no request, and a deleted one comes back"
  (routes/model:plan! (list a b) 'gravel)
  (let ([id (routes/model:save-as! "Loop")]
        [figures (routes/model:figures)])
    (routes/model:set-preferences! '((way . shortest)))
    (routes/model:wait)
    (asked)
    (routes/model:open! id)
    (routes/model:wait)
    (check-equal? '() (asked))
    (check-equal? figures (routes/model:figures))
    (check-equal? '("Loop") (map (lambda (r) (field 'name r)) (routes/model:saved)))
    (routes/model:rename! id "Ride")
    (check-equal? "Ride" (field 'name (routes/model:summary)))
    (let ([copy (routes/model:copy! id)])
      (routes/model:delete! id)
      (check-equal? '("Ride, copy") (map (lambda (r) (field 'name r)) (routes/model:saved)))
      (check-equal? (list id) (map (lambda (r) (field 'id r)) (routes/model:deleted)))
      (routes/model:restore! id)
      (check-equal? 2 (length (routes/model:saved)))
      (routes/model:delete! copy))))

(test "the draft and its stretches are kept at once, so a restart finds them"
  (routes/model:plan! (list a b) 'cycling)
  (let ([state (routes/store:draft)]
        [kept (length (routes/store:stretches))])
    (routes/model:add-point! c)
    (check (not (equal? state (routes/store:draft))))
    (routes/model:wait)
    (check-equal? (+ kept 1) (length (routes/store:stretches)))))

(test "places are found by coordinates, by saved names and then by the search service"
  (check-equal? '(-105.28 . 40.015) (field 'position (car (routes/model:search "40°0'54\"N 105°16'48\"W"))))
  (check-equal? '(-105.28 . 40.015) (field 'position (car (routes/model:search "N 40 0.9 W 105 16.8"))))
  (check-equal? '(-105.28 . 40.015) (field 'position (car (routes/model:search "40.015, -105.28"))))
  (routes/model:save-place! "Home" '(-105.3 . 40.0))
  (check-equal? '("saved" "peak") (map (lambda (r) (field 'kind r)) (routes/model:search "om")))
  (routes/model:plan! (list "home" "Faulhorn") 'hiking)
  (check-equal? '("Home" "Faulhorn") (names)))

(test "the hook tells of gestures and of stretches worked out"
  (define told '())
  (hooks:add! routes/model:changed (lambda (what) (set! told (cons what told))))
  (routes/model:plan! (list a b) 'running)
  (check (memq 'route told))
  (check (memq 'stretches told)))

(test "a route exported as GPX and imported again has the same line and named points"
  (define path (string-append (getenv "TMPDIR") "/loop.gpx"))
  (define (line)
    (let ([profile (routes/model:profile)])
      (list (field 'longitude profile) (field 'latitude profile) (field 'height profile))))
  (routes/model:plan! (list a b c) 'gravel)
  (routes/model:name-point! 1 "Ford")
  (let ([before (line)]
        [name-at-b (cons (cadr (names)) (cadr (positions)))])
    (routes/model:export-gpx! path)
    (routes/model:clear!)
    (routes/model:import-gpx! path)
    (check-equal? before (line))
    (check (member name-at-b (map cons (names) (positions))))
    (check (routes/model:undo!))
    (check-equal? '() (positions))))

(test "a file the planner wrote gives the same plan back, and one whose line has changed since does not"
  (define path (string-append (getenv "TMPDIR") "/plan.gpx"))
  (define (plan)
    (list (positions) (names) (map (lambda (p) (field 'note p)) (routes/model:points))
      (map (lambda (k) (eq? k 'straight)) (kinds)) (field 'sport (routes/model:summary))))
  (define (text) (call-with-input-file path get-string-all))
  (routes/model:plan! (list a b c d a) 'running)
  (routes/model:name-point! 1 "Ford & <stile>")
  (routes/model:note-point! 2 "Gate > here")
  (routes/model:set-straight! 2 #t)
  (routes/model:wait)
  (let ([before (plan)])
    (routes/model:export-gpx! path)
    (routes/model:plan! (list c d) 'gravel)
    (routes/model:import-gpx! path)
    (check-equal? before (plan))
    ;; Written again, then changed as another program might.
    (routes/model:export-gpx! path)
    (let ([written (text)])
      (call-with-output-file path
        (lambda (p)
          (let* ([tag "</trkseg>"]
                 [at (let find ([i 0]) (if (string=? tag (substring written i (+ i (string-length tag)))) i (find (+ i 1))))])
            (put-string p (substring written 0 at))
            (put-string p "<trkpt lat=\"40.001\" lon=\"-105.25\"/>")
            (put-string p (substring written at (string-length written)))))
        'truncate))
    (routes/model:import-gpx! path)
    (check-equal? '(-105.25 . 40.001) (car (last-pair (positions))))))

(test "a waypoint beside an imported line is a named point where the file puts it, so that one up to 250 m from its way comes back"
  (define path (string-append (getenv "TMPDIR") "/beside.gpx"))
  (call-with-output-file path
    (lambda (p)
      (put-string p "<gpx version=\"1.1\" xmlns=\"http://www.topografix.com/GPX/1/1\"><wpt lat=\"40.022\" lon=\"-105.2825\"><name>Spring</name></wpt><trk><trkseg><trkpt lat=\"40.015\" lon=\"-105.28\"><ele>100</ele></trkpt><trkpt lat=\"40.022\" lon=\"-105.28\"><ele>100</ele></trkpt><trkpt lat=\"40.03\" lon=\"-105.28\"><ele>100</ele></trkpt></trkseg></trk></gpx>"))
    'replace)
  (routes/model:import-gpx! path)
  (check (member (cons "Spring" '(-105.2825 . 40.022)) (map cons (names) (positions))))
  (check-equal? '(given given) (kinds))
  (routes/model:clear!))

(test "a straight stretch made without the terrain tiles has its heights once they can be had, saved or not"
  (define tiles (routes/terrain:address))
  (options:set! routes/terrain:address "http://127.0.0.1:1/{z}/{x}/{y}.png")
  (routes/model:plan! (list '(-100.02 . 30.0) '(-100.0 . 30.01)) 'hand)
  (check-equal? #f (field 'highest (routes/model:figures)))
  (let ([id (routes/model:save-as! "Offline")])
    (options:set! routes/terrain:address tiles)
    (routes/model:heighten!)
    (routes/model:wait)
    (check-equal? 1234.5 (field 'highest (routes/model:figures)))
    (check-equal? #f (field 'highest (routes/model:figures id)))
    (routes/model:heighten! id)
    (test-runner:wait-for-value #t (lambda () (and (field 'highest (routes/model:figures id)) #t)))
    (check-equal? 1234.5 (field 'highest (routes/model:figures id)))
    (check-equal? 0.0 (cond [(find (lambda (r) (eqv? (field 'id r) id)) (routes/model:saved))
                             => (lambda (r) (field 'climb r))]))
    (routes/model:delete! id)))

(test "a way that goes far round under a trail limit says so"
  (define (kinds-warned) (map (lambda (w) (field 'kind w)) (field 'warnings (routes/model:summary))))
  (routes/model:plan! (list '(7.5 . 46.0) '(7.52 . 46.0)) 'hiking)
  (check-equal? '(detour) (kinds-warned))
  (let ([warning (car (field 'warnings (routes/model:summary)))])
    (check (< 1000 (field 'more warning) (field 'length warning))))
  (routes/model:set-sport! 'gravel)
  (routes/model:wait)
  (check-equal? '() (kinds-warned)))

(test "the warnings of one kind are one line, and what a hiker has most to lose by comes first"
  (define (warned kind text at length . more)
    (append (list (cons 'kind kind) (cons 'text text) (cons 'at at) (cons 'length length)) more))
  (define (detour at)
    (warned 'detour "A long way round" at 2000.0 '(because . "trails above T3 left out") '(more . 1200.0)))
  (define notes
    (routes/screen:notes
      (list (cons 'points '())
            (cons 'warnings (list (warned 'steps "Steps" 0.0 3.0) (detour 100.0) (warned 'ferry "Ferry" 500.0 3000.0)
                              (detour 5000.0) (warned 'grade "Trail harder than T3" 9000.0 400.0)
                              (warned 'steps "Steps" 9500.0 20.0) (warned 'far "No way is near a point" 0.0 5.0))))
      '()))
  (options:set! activities/text:units 'imperial)
  (check-equal? '(grade ferry detour steps) (map cadr notes))
  (check-equal?
    '("Trail harder than T3 for 0.2 mi" "Ferry for 1.9 mi"
      "A long way round in 2 places, 1.5 mi more: trails above T3 left out" "Steps in 2 places, 80 ft in all")
    (map (lambda (note) (routes/screen:warning-text (cadr note) (caddr note))) notes))
  (options:set! activities/text:units 'metric))

(test "a place at the start of the route says so, and a short length reads in tens"
  (options:set! activities/text:units 'imperial)
  (check-equal? '("at the start" "at the start" "at 100 ft" "at 0.3 mi")
    (map routes/screen:at-text '(0.0 29.0 31.0 500.0)))
  (check-equal? '("0 ft" "10 ft" "10 ft" "490 ft") (map routes/screen:length-text '(0.0 1.0 3.0 150.0)))
  (options:set! activities/text:units 'metric))

(test "a route saved while a stretch is being worked out is the one on screen then, whatever is done meanwhile"
  (define moved '(-105.2912 . 40.031))
  (routes/model:plan! (list a b c) 'hiking)
  (let ([id (routes/model:save-as! "Precious")])
    (asked)
    (stand-in-hold! server)
    (routes/model:move-point! 1 moved)
    (test-runner:wait-until (lambda () (pair? (asked))))
    (let ([saving (spawn-task (lambda (restore) (routes/model:save!)))])
      (test-runner:wait-until (lambda () (eq? (task-state saving) 'paused)))
      (routes/model:clear!)
      (stand-in-release! server)
      (join-task saving))
    (check-equal? (list a moved c) (map (lambda (p) (field 'position p)) (routes/model:points id)))
    (check-equal? "Precious" (field 'name (routes/model:summary id)))
    (check-equal? '() (positions))
    (routes/model:delete! id)))

(test "an unsaved draft that undo brings back after another route's first save is saved as a new one"
  (routes/model:clear!)
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:clear!)
  (routes/model:plan! (list c d) 'hiking)
  (let ([id (routes/model:save-as! "Theirs")])
    (routes/model:undo!)
    (routes/model:undo!)
    (check-equal? (list a b) (positions))
    (let ([mine (routes/model:save!)])
      (check (not (= id mine)))
      (check-equal? (list c d) (map (lambda (p) (field 'position p)) (routes/model:points id)))
      (routes/model:delete! id)
      (routes/model:delete! mine))))

(test "no more than three requests are with the engine at once"
  (define many (map (lambda (i) (cons (- -105.2 (* i 0.01)) 40.1)) (iota 9)))
  (routes/model:clear!)
  (asked)
  (stand-in-hold! server)
  (let ([planning (spawn-task (lambda (restore) (routes/model:plan! many 'hiking)))]
        [seen 0])
    (define (count!) (set! seen (+ seen (length (asked)))) seen)
    (test-runner:wait-until (lambda () (>= (count!) 3)))
    (timers:sleep 0.5)
    (check-equal? 3 (count!))
    (stand-in-release! server)
    (join-task planning)
    (check-equal? (make-list 8 'done) (states))
    (check-equal? 8 (count!))))

(test "a drag of a loop's start moves its end too"
  (define start '(-105.282 . 40.017))
  (routes/model:plan! (list a b c) 'hiking)
  (routes/model:close-loop!)
  (routes/model:move-point! 0 start)
  (routes/model:wait)
  (check-equal? (list start b c start) (positions))
  (check-equal? start (car (reverse (field 'line (car (reverse (routes/model:stretches))))))))

(test "a renamed route counts as changed since it was saved"
  (routes/model:plan! (list a b) 'hiking)
  (let ([id (routes/model:save-as! "Before")])
    (check (not (routes/model:draft-changed?)))
    (routes/model:set-name! "After")
    (check (routes/model:draft-changed?))
    (routes/model:delete! id)))

(test "bad heights in an imported line neither take for ever nor stop the figures"
  (define path (string-append (getenv "TMPDIR") "/heights.gpx"))
  (call-with-output-file path
    (lambda (p)
      (put-string p "<gpx version=\"1.1\" xmlns=\"http://www.topografix.com/GPX/1/1\"><trk><trkseg>")
      (do ([i 0 (+ i 1)]) ((= i 200))
        (format p "<trkpt lat=\"~,6f\" lon=\"-105.28\"><ele>~a</ele></trkpt>" (+ 40.0 (* i 0.0001))
          (case i [(50) 0] [(150) -9999] [else 1700])))
      (put-string p "</trkseg></trk></gpx>"))
    'replace)
  (routes/model:import-gpx! path)
  (check (< (field 'time (routes/model:summary)) 20000)))

(test "the undo history outlives a restart, with the lines of an imported route"
  (routes/model:import-gpx! (string-append (getenv "TMPDIR") "/beside.gpx"))
  (routes/model:clear!)
  (routes/model:plan! (list a b) 'hiking)
  (let-values ([(status errors) (test-runner:run-file "restart/undo.ss" (getenv "HOME"))])
    (check-equal? "" errors)
    (check-equal? 0 status)))

(test "the route being planned counts as deleted while the route it was saved as is"
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:wait)
  (let ([id (routes/model:save!)])
    (check-equal? #f (routes/model:draft-deleted?))
    (routes/model:delete! id)
    (check-equal? #t (routes/model:draft-deleted?))
    (check-equal? #f (field 'id (routes/model:summary)))
    (routes/model:restore! id)
    (check-equal? #f (routes/model:draft-deleted?))
    (check-equal? id (field 'id (routes/model:summary)))
    ;; Saving what is no longer saved makes a route of its own.
    (routes/model:delete! id)
    (let ([new (routes/model:save!)])
      (check (not (eqv? id new)))
      (check-equal? new (field 'id (routes/model:summary)))
      (check (not (memv id (map (lambda (e) (field 'id e)) (routes/model:saved))))))))
