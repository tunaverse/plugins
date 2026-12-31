#!tuna
(plugin routes)
(import (brouter) (options) (hooks)
        (routes state) (routes figures) (routes geometry) (routes coordinates) (routes gpx)
        (routes store) (routes terrain) (routes search))

;; The procedures are called in a task on the main thread, where brouter's
;; work; those that wait pause it.

(define %self (current-owner))

(options:define-option speeds default-speeds
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (memq (car e) sports) (real? (cdr e)) (> (cdr e) 0))) v)))
  "The speed on the flat in km/h that times are worked out from, for each sport.")

(options:define-option gpx-as 'track (lambda (v) (memq v '(track route)))
  "Whether routes:export-gpx! writes the line as a track or as a route.")

(hooks:define-hook changed
  "Called after the route being planned changes, with route when a gesture changed it and stretches when a stretch was worked out.")

;;; The draft

(define %state #f)
(define %undo '())
(define %redo '())

;; What each stretch key came to: #(done longitude latitude height tags
;; neighbours), or #(failed reason end metres nearest message).
(define %results (make-hashtable string-hash string=?))
(define %working (make-hashtable string-hash string=?))

(define (%done? result) (and result (eq? (vector-ref result 0) 'done)))

(define (%ensure!)
  (unless %state
    (let ([state (or (routes/store:draft)
                     (empty-state 'hiking (brouter:normalize-preferences '())))]
          [kept (routes/store:stretches)])
      (set! %state state)
      (let ([keys (stretch-keys state)])
        (for-each (lambda (entry)
                    (if (member (car entry) keys) (hashtable-set! %results (car entry) (cdr entry))))
          kept)
        (routes/store:delete-stretches! (filter (lambda (key) (not (member key keys))) (map car kept))))
      (%schedule!))))

(define (%change! state)
  (unless (equal? state %state)
    (set! %undo (cons %state %undo))
    (set! %redo '())
    (%show! state)))

(define (%show! state)
  (set! %state state)
  (routes/store:write-draft! state)
  (%schedule!)
  (changed 'route))

(define (undo!)
  "Takes back the last gesture; returns #f when there is none."
  (%ensure!)
  (and (pair? %undo)
       (let ([state (car %undo)])
         (set! %redo (cons %state %redo))
         (set! %undo (cdr %undo))
         (%show! state)
         #t)))

(define (redo!)
  "Does again the gesture last taken back; returns #f when there is none."
  (%ensure!)
  (and (pair? %redo)
       (let ([state (car %redo)])
         (set! %undo (cons %state %undo))
         (set! %redo (cdr %redo))
         (%show! state)
         #t)))

;;; Working out stretches

(define %straight-spacing 30.0)

;; A straight stretch is sampled, so that it has a climb.
(define (%straight from to)
  (let* ([n (max 1 (min 2000 (exact (ceiling (/ (brouter:distance from to) %straight-spacing)))))]
         [longitude (make-flvector (+ n 1))]
         [latitude (make-flvector (+ n 1))])
    (do ([i 0 (+ i 1)]) ((> i n))
      (let ([t (/ (inexact i) n)])
        (flvector-set! longitude i (+ (car from) (* t (- (car to) (car from)))))
        (flvector-set! latitude i (+ (cdr from) (* t (- (cdr to) (cdr from)))))))
    (vector 'done longitude latitude (routes/terrain:heights longitude latitude) (make-vector (+ n 1) '()) '())))

(define (%reason-of c)
  (if (message-condition? c)
      (apply format (condition-message c) (if (and (format-condition? c) (irritants-condition? c)) (condition-irritants c) '()))
      (format "~s" c)))

(define (%failed reason end metres nearest message)
  (vector 'failed reason end metres nearest message))

(define (%work leg from to sport preferences)
  (guard (c [(brouter:failed? c)
             (let ([reason (brouter:failed-reason c)])
               (case reason
                 [(far-from far-to)
                  (let* ([end (if (eq? reason 'far-from) from to)]
                         [nearest (guard (c [(brouter:failed? c) #f]) (brouter:nearest end))])
                    (%failed 'far (if (eq? reason 'far-from) 'from 'to) (and nearest (brouter:distance end nearest)) nearest
                      "No way is near this point"))]
                 [else (%failed reason #f #f #f (condition-message c))]))]
            [(and (not (cancelled? c)) (not (warning-only? c)))
             (%failed 'engine #f #f #f (%reason-of c))])
    (cond
      [(or (eq? leg 'straight) (eq? sport 'hand)) (%straight from to)]
      [(given? leg) (%failed 'engine #f #f #f "The line kept for this stretch is gone")]
      [else
       (let ([way (brouter:route from to sport preferences)])
         (vector 'done (brouter:way-longitude way) (brouter:way-latitude way) (brouter:way-height way)
           (brouter:way-tags way) (brouter:way-neighbours way)))])))

(define (%start! key leg from to sport preferences)
  (hashtable-set! %working key #t)
  (let ([task (call-as-owner %self
                (lambda ()
                  (spawn-task
                    (lambda (restore)
                      (let ([result (%work leg from to sport preferences)])
                        (hashtable-delete! %working key)
                        (hashtable-set! %results key result)
                        (when (%done? result) (routes/store:write-stretch! key result))
                        (changed 'stretches))))))])
    (when (hashtable-contains? %working key)
      (hashtable-set! %working key task))))

(define (%schedule!)
  (let loop ([keys (stretch-keys %state)] [i 0])
    (unless (null? keys)
      (let ([key (car keys)])
        (unless (or (hashtable-contains? %results key) (hashtable-contains? %working key))
          (let-values ([(from to) (stretch-ends %state i)])
            (%start! key (list-ref (state-legs %state) i) from to (state-sport %state) (state-preferences %state)))))
      (loop (cdr keys) (+ i 1)))))

(define (wait)
  "Pauses the task until every stretch of the route is worked out or has failed."
  (%ensure!)
  (let loop ()
    (let ([task (exists (lambda (key) (hashtable-ref %working key #f)) (stretch-keys %state))])
      (when task
        (join-task task)
        (loop)))))

(define (retry!)
  "Works out again every stretch that failed."
  (%ensure!)
  (let-values ([(keys results) (hashtable-entries %results)])
    (vector-for-each (lambda (key result) (unless (%done? result) (hashtable-delete! %results key))) keys results))
  (%schedule!)
  (changed 'stretches))

(define (%routed-positions)
  (if (eq? (state-sport %state) 'hand)
      '()
      (map point-position (state-points %state))))

(define (needs)
  "Returns what has to be downloaded before the route's ways can be worked out, as brouter:needs does."
  (%ensure!)
  (brouter:needs (%routed-positions)))

(define (neighbour-needs)
  "Returns a need for each map area beside the route that is not on disk: ways near its edge may be passed over without it."
  (%ensure!)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (key)
                (let ([result (hashtable-ref %results key #f)])
                  (when (%done? result)
                    (for-each (lambda (name) (hashtable-set! table name #t)) (vector-ref result 5)))))
      (stretch-keys %state))
    (brouter:area-needs (list-sort string<? (vector->list (hashtable-keys table))))))

(define (fetch! . needed)
  "Downloads NEEDED, or what routes:needs returns, and works out what failed for want of it; call it once the user has agreed."
  (brouter:fetch! (if (pair? needed) (car needed) (needs)))
  (retry!))

;;; Reading the route

(define (%results-of state)
  (map (lambda (key) (hashtable-ref %results key #f)) (stretch-keys state)))

(define (%length-of result)
  (if (%done? result) (line-length (vector-ref result 1) (vector-ref result 2)) 0.0))

(define (%speed)
  (cond [(assq (state-sport %state) (speeds)) => cdr]
        [else (cdr (assq (state-sport %state) default-speeds))]))

(define (figures)
  "Returns the figures of the route, an association list: distance, climb, descent, highest, lowest and time in metres and seconds, the lengths by slope, surface, way and grade, the warnings, and how many stretches are still being worked out or failed, which the figures leave out."
  (%ensure!)
  (let* ([results (%results-of %state)]
         [figures (route-figures (state-sport %state) (state-preferences %state) (%speed) results)]
         [points (points)]
         [far (filter (lambda (p) (cdr (assq 'far p))) points)])
    (append
      (map (lambda (entry)
             (if (eq? (car entry) 'warnings)
                 (cons 'warnings
                   (append (cdr entry)
                     (map (lambda (p)
                            (list (cons 'kind 'far) (cons 'text "No way is near a point")
                                  (cons 'at (cdr (assq 'at p))) (cons 'length (cdr (assq 'far p)))))
                       far)))
                 entry))
        figures)
      (list (cons 'waiting (length (filter not results)))
            (cons 'failed (length (filter (lambda (r) (and r (not (%done? r)))) results)))))))

(define (profile)
  "Returns the samples along the worked out stretches: an association list of vectors with an entry for each point, the distance along, longitude, latitude, height, slope, surface, way, grade, tags, stretch and run."
  (%ensure!)
  (route-profile (state-sport %state) (%results-of %state)))

(define (stretches)
  "Returns the stretches of the route, each an association list: its kind, routed, straight or given; its state, done, working or failed; the reason and message of a failure; its line, a list of (longitude . latitude); and its length in metres."
  (%ensure!)
  (map (lambda (leg result)
         (list (cons 'kind (cond [(given? leg) 'given] [(eq? leg 'straight) 'straight] [(eq? (state-sport %state) 'hand) 'straight] [else 'routed]))
               (cons 'state (cond [(not result) 'working] [(%done? result) 'done] [else 'failed]))
               (cons 'reason (and result (not (%done? result)) (vector-ref result 1)))
               (cons 'message (and result (not (%done? result)) (vector-ref result 5)))
               (cons 'line (if (%done? result)
                               (let ([longitude (vector-ref result 1)] [latitude (vector-ref result 2)])
                                 (map (lambda (i) (cons (flvector-ref longitude i) (flvector-ref latitude i)))
                                   (iota (flvector-length longitude))))
                               '()))
               (cons 'length (%length-of result))))
    (state-legs %state) (%results-of %state)))

;; A failure at either end of a stretch is its point's.
(define (%far-at i results)
  (exists (lambda (k end)
            (and (>= k 0) (< k (length results))
                 (let ([r (list-ref results k)])
                   (and r (not (%done? r)) (eq? (vector-ref r 1) 'far) (eq? (vector-ref r 2) end) r))))
    (list (- i 1) i) '(to from)))

(define (points)
  "Returns the points of the route, each an association list: its position, name and note, how far in metres it is from any way or #f, the nearest position on a way, and the distance along the route to it."
  (%ensure!)
  (let ([results (%results-of %state)])
    (let loop ([points (state-points %state)] [i 0] [at 0.0] [out '()])
      (if (null? points)
          (reverse out)
          (let ([p (car points)] [far (%far-at i results)])
            (loop (cdr points) (+ i 1)
              (+ at (if (< i (length results)) (%length-of (list-ref results i)) 0.0))
              (cons (list (cons 'position (point-position p)) (cons 'name (point-name p)) (cons 'note (point-note p))
                          (cons 'far (and far (or (vector-ref far 3) +inf.0)))
                          (cons 'nearest (and far (vector-ref far 4)))
                          (cons 'at at))
                out)))))))

(define (summary)
  "Returns the route being planned, an association list of its name, sport, preferences, notes, saved id, points and figures, with what has to be downloaded."
  (%ensure!)
  (append
    (list (cons 'name (state-name %state)) (cons 'sport (state-sport %state))
          (cons 'preferences (state-preferences %state)) (cons 'notes (state-notes %state))
          (cons 'id (state-id %state)) (cons 'points (points)))
    (figures)
    (list (cons 'needs
            (map (lambda (need)
                   (list (cons 'kind (brouter:need-kind need)) (cons 'name (brouter:need-name need))
                         (cons 'title (brouter:need-title need)) (cons 'size (brouter:need-size need))
                         (cons 'server (brouter:need-server need))))
              (needs))))))

;;; Gestures

(define (%check-index who i items)
  (unless (and (fixnum? i) (< -1 i (length items)))
    (assertion-violation who "not an index" i (length items))))

(define (%check-position who v)
  (unless (and (pair? v) (real? (car v)) (real? (cdr v)) (<= -180 (car v) 180) (<= -90 (cdr v) 90))
    (assertion-violation who "not a (longitude . latitude)" v)))

(define (%check-text who v)
  (unless (or (not v) (string? v)) (assertion-violation who "neither a string nor #f" v)))

(define (%point-of who at name)
  (%check-position who at)
  (%check-text who name)
  (point (position (car at) (cdr at)) name #f))

(define (add-point! at . name)
  "Adds a point at the (longitude . latitude) AT, named NAME, at the end of the route."
  (%ensure!)
  (%change! (append-point %state (%point-of 'routes:add-point! at (and (pair? name) (car name))) #f)))

(define (%distance-to-stretch at i)
  (let-values ([(from to) (stretch-ends %state i)])
    (let ([result (list-ref (%results-of %state) i)])
      (if (%done? result)
          (let ([longitude (vector-ref result 1)] [latitude (vector-ref result 2)])
            (let loop ([k 1] [best (brouter:distance at from)])
              (if (< k (flvector-length longitude))
                  (loop (+ k 1)
                    (min best (distance-to-segment at (cons (flvector-ref longitude (- k 1)) (flvector-ref latitude (- k 1)))
                                (cons (flvector-ref longitude k) (flvector-ref latitude k)))))
                  best)))
          (distance-to-segment at from to)))))

(define (insert-point! at . name)
  "Puts a point at the (longitude . latitude) AT, named NAME, into the stretch nearest to it, or at the end of a route of fewer than two points."
  (%ensure!)
  (let ([p (%point-of 'routes:insert-point! at (and (pair? name) (car name)))]
        [n (length (state-legs %state))])
    (if (= n 0)
        (%change! (append-point %state p #f))
        (let loop ([i 1] [best 0] [most (%distance-to-stretch at 0)])
          (if (< i n)
              (let ([d (%distance-to-stretch at i)])
                (if (< d most) (loop (+ i 1) i d) (loop (+ i 1) best most)))
              (%change! (insert-point %state (+ best 1) p)))))))

(define (move-point! i at)
  "Moves the point I to the (longitude . latitude) AT."
  (%ensure!)
  (%check-index 'routes:move-point! i (state-points %state))
  (%check-position 'routes:move-point! at)
  (%change! (move-point %state i (position (car at) (cdr at)))))

(define (snap-point! i)
  "Moves the point I, which is far from any way, to the nearest one."
  (%ensure!)
  (%check-index 'routes:snap-point! i (state-points %state))
  (let ([nearest (cdr (assq 'nearest (list-ref (points) i)))])
    (when nearest (move-point! i nearest))))

(define (delete-points! indices)
  "Deletes the points at INDICES in one gesture."
  (%ensure!)
  (for-each (lambda (i) (%check-index 'routes:delete-points! i (state-points %state))) indices)
  (%change! (delete-points %state indices)))

(define (delete-point! i)
  "Deletes the point I; its neighbours are joined."
  (delete-points! (list i)))

(define (reorder-point! from to)
  "Moves the point FROM to the place TO in the order of the route."
  (%ensure!)
  (%check-index 'routes:reorder-point! from (state-points %state))
  (%check-index 'routes:reorder-point! to (state-points %state))
  (%change! (reorder-point %state from to)))

(define (%with-point i change)
  (let ([points (state-points %state)])
    (with-state %state 'points (map (lambda (p k) (if (= k i) (change p) p)) points (iota (length points))))))

(define (name-point! i name)
  "Names the point I, or unnames it when NAME is #f."
  (%ensure!)
  (%check-index 'routes:name-point! i (state-points %state))
  (%check-text 'routes:name-point! name)
  (%change! (%with-point i (lambda (p) (point-with p name (point-note p))))))

(define (note-point! i note)
  "Sets the note of the point I, or takes it away when NOTE is #f."
  (%ensure!)
  (%check-index 'routes:note-point! i (state-points %state))
  (%check-text 'routes:note-point! note)
  (%change! (%with-point i (lambda (p) (point-with p (point-name p) note)))))

(define (set-name! name)
  "Names the route."
  (%ensure!)
  (%check-text 'routes:set-name! name)
  (%change! (with-state %state 'name name)))

(define (set-notes! notes)
  "Sets the notes of the route."
  (%ensure!)
  (%check-text 'routes:set-notes! notes)
  (%change! (with-state %state 'notes notes)))

(define (set-straight! i straight?)
  "Makes the stretch I straight, or follow ways when STRAIGHT? is #f."
  (%ensure!)
  (%check-index 'routes:set-straight! i (state-legs %state))
  (%change! (set-straight %state i straight?)))

(define %lines 0)

(define (%keep-line! longitude latitude height tags)
  (set! %lines (+ %lines 1))
  (let* ([now (current-time 'time-utc)]
         [leg (cons 'given (format "~a.~a.~a" (time-second now) (time-nanosecond now) %lines))]
         [key (format "~s" leg)]
         [result (vector 'done longitude latitude height tags '())])
    (hashtable-set! %results key result)
    (routes/store:write-stretch! key result)
    leg))

(define (%flvector-reverse v)
  (let* ([n (flvector-length v)] [out (make-flvector n)])
    (do ([i 0 (+ i 1)]) ((= i n) out)
      (flvector-set! out i (flvector-ref v (- n 1 i))))))

(define (%flip leg)
  (let ([result (hashtable-ref %results (format "~s" leg) #f)])
    (if (%done? result)
        (%keep-line! (%flvector-reverse (vector-ref result 1)) (%flvector-reverse (vector-ref result 2))
          (%flvector-reverse (vector-ref result 3)) (list->vector (reverse (vector->list (vector-ref result 4)))))
        'routed)))

(define (reverse!)
  "Turns the route round."
  (%ensure!)
  (%change! (reverse-route %state %flip)))

(define (close-loop!)
  "Adds a stretch from the last point back to the first."
  (%ensure!)
  (%change! (close-loop %state)))

(define (out-and-back!)
  "Comes back to the start the way the route went."
  (%ensure!)
  (%change! (out-and-back %state %flip)))

(define (set-start! i)
  "Begins a loop at its point I."
  (%ensure!)
  (%check-index 'routes:set-start! i (state-points %state))
  (%change! (set-start %state i)))

(define (clear!)
  "Empties the route, keeping its sport and preferences."
  (%ensure!)
  (%change! (empty-state (state-sport %state) (state-preferences %state))))

(define (set-sport! sport)
  "Sets the sport, one of hiking, running, cycling, road, gravel, mtb and hand, and works the route out again."
  (%ensure!)
  (unless (memq sport sports) (assertion-violation 'routes:set-sport! "not a sport" sport))
  (%change! (with-state %state 'sport sport)))

(define (set-preferences! preferences)
  "Sets the preferences, an association list that brouter:normalize-preferences accepts, and works the route out again."
  (%ensure!)
  (%change! (with-state %state 'preferences (brouter:normalize-preferences preferences))))

;;; Keeping

(define %sport-labels
  '((hiking . "Hike") (running . "Run") (cycling . "Ride") (road . "Road ride") (gravel . "Gravel ride")
    (mtb . "Mountain bike ride") (hand . "Route")))

(define (%default-name)
  (let* ([points (state-points %state)]
         [first (and (pair? points) (point-name (car points)))]
         [last (and (pair? points) (point-name (car (last-pair points))))])
    (cond
      [(and first last (not (string=? first last))) (string-append first " to " last)]
      [(or first last (exists point-name points))
       => (lambda (name) (format "~a by ~a" (cdr (assq (state-sport %state) %sport-labels)) name))]
      [else (format "~a of ~,1f km" (cdr (assq (state-sport %state) %sport-labels))
              (/ (cdr (assq 'distance (figures))) 1000))])))

;; Saving is no gesture: the draft, and every state undo can return to,
;; learn the id it was saved under.
(define (%saved-as! old id name)
  (let ([rename (lambda (s) (if (equal? (state-id s) old) (with-state s 'id id) s))])
    (set! %undo (map rename %undo))
    (set! %redo (map rename %redo))
    (set! %state (with-state %state 'id id 'name name))
    (routes/store:write-draft! %state)
    (changed 'route)))

(define (%save! id name)
  (wait)
  (let ([name (or name (state-name %state) (%default-name))])
    (let* ([figures (figures)]
           [old (state-id %state)]
           [kept (filter values
                   (map (lambda (key)
                          (let ([result (hashtable-ref %results key #f)])
                            (and (%done? result) (cons key result))))
                     (stretch-keys %state)))]
           [saved (routes/store:save-route! id name (state-sport %state)
                    (cdr (assq 'distance figures)) (cdr (assq 'climb figures))
                    (with-state %state 'name name) kept)])
      (%saved-as! old saved name)
      saved)))

(define (save!)
  "Saves the route over the one it was opened or saved as, or as a new one, and returns its id."
  (%ensure!)
  (%save! (state-id %state) #f))

(define (save-as! name)
  "Saves the route as a new one named NAME, and returns its id."
  (%ensure!)
  (unless (string? name) (assertion-violation 'routes:save-as! "not a string" name))
  (%save! #f name))

(define (saved)
  "Returns the saved routes, newest first, each an association list of id, name, sport, distance, climb, created and changed."
  (routes/store:summaries #f))

(define (deleted)
  "Returns the deleted routes that routes:restore! brings back."
  (routes/store:summaries #t))

(define (%check-saved who id)
  (unless (and (fixnum? id) (routes/store:summary id)) (assertion-violation who "not a saved route's id" id)))

(define (open! id)
  "Makes the saved route ID the route being planned, its lines as they were saved."
  (%ensure!)
  (%check-saved 'routes:open! id)
  (let ([route (routes/store:load-route id)])
    (unless route (assertion-violation 'routes:open! "a deleted route" id))
    (for-each (lambda (entry)
                (hashtable-set! %results (car entry) (cdr entry))
                (routes/store:write-stretch! (car entry) (cdr entry)))
      (cdr route))
    (%change! (with-state (car route) 'id id 'name (cdr (assq 'name (routes/store:summary id)))))))

(define (rename! id name)
  "Names the saved route ID."
  (%ensure!)
  (%check-saved 'routes:rename! id)
  (unless (string? name) (assertion-violation 'routes:rename! "not a string" name))
  (routes/store:rename-route! id name)
  (when (equal? (state-id %state) id)
    (%saved-as! id id name)))

(define (copy! id . name)
  "Copies the saved route ID as NAME and returns the copy's id."
  (%check-saved 'routes:copy! id)
  (routes/store:copy-route! id (if (pair? name) (car name) (format "~a, copy" (cdr (assq 'name (routes/store:summary id)))))))

(define (delete! id)
  "Deletes the saved route ID; routes:restore! brings it back."
  (%check-saved 'routes:delete! id)
  (routes/store:set-deleted! id #t))

(define (restore! id)
  "Brings the deleted route ID back."
  (%check-saved 'routes:restore! id)
  (routes/store:set-deleted! id #f))

;;; Places

(define (save-place! name at)
  "Keeps the (longitude . latitude) AT under NAME, to be found by it."
  (unless (string? name) (assertion-violation 'routes:save-place! "not a string" name))
  (%check-position 'routes:save-place! at)
  (routes/store:save-place! name at))

(define (places)
  "Returns the saved places, pairs of a name and a (longitude . latitude)."
  (routes/store:places))

(define (delete-place! name)
  "Forgets the saved place NAME."
  (routes/store:delete-place! name))

(define (%contains? text part)
  (let ([text (string-downcase text)] [part (string-downcase part)])
    (let loop ([i 0])
      (and (<= (+ i (string-length part)) (string-length text))
           (or (string=? part (substring text i (+ i (string-length part)))) (loop (+ i 1)))))))

(define (%near)
  (%ensure!)
  (and (pair? (state-points %state)) (point-position (car (last-pair (state-points %state))))))

(define (%found name detail kind at)
  (list (cons 'name name) (cons 'detail detail) (cons 'kind kind) (cons 'position at)))

(define (search text)
  "Returns the places TEXT names, each an association list of name, detail, kind and position: the coordinates it writes, or else saved places holding it and what the search service finds, asked only here."
  (unless (string? text) (assertion-violation 'routes:search "not a string" text))
  (cond
    [(parse-coordinates text) => (lambda (at) (list (%found text "" "coordinates" at)))]
    [else
     (append
       (map (lambda (p) (%found (car p) "" "saved" (cdr p)))
         (filter (lambda (p) (%contains? (car p) text)) (places)))
       (routes/search:photon text (%near)))]))

(define (%place who v)
  (cond
    [(and (pair? v) (real? (car v))) (%check-position who v) (cons v #f)]
    [(string? v)
     (cond
       [(parse-coordinates v) => (lambda (at) (cons at #f))]
       [(find (lambda (p) (string-ci=? (car p) v)) (places)) => (lambda (p) (cons (cdr p) (car p)))]
       [else
        (let ([found (routes/search:photon v (%near))])
          (when (null? found) (errorf who "no place is found for ~s" v))
          (cons (cdr (assq 'position (car found))) (cdr (assq 'name (car found)))))])]
    [else (assertion-violation who "neither a (longitude . latitude) nor a place's name" v)]))

(define (plan! places . rest)
  "Plans a route from the first of PLACES through the rest to the last, each a (longitude . latitude), coordinates or a place's name, waits for it, and returns routes:summary. SPORT and PREFERENCES follow, and then FETCH?, which downloads what is needed without asking; without it the summary's needs list what to ask for. The route replaces the one being planned, which one undo brings back."
  (%ensure!)
  (unless (and (list? places) (>= (length places) 2))
    (assertion-violation 'routes:plan! "not two places or more" places))
  (let* ([sport (if (pair? rest) (car rest) (state-sport %state))]
         [preferences (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) '())]
         [fetch? (and (pair? rest) (pair? (cdr rest)) (pair? (cddr rest)) (caddr rest))])
    (unless (memq sport sports) (assertion-violation 'routes:plan! "not a sport" sport))
    (let* ([preferences (brouter:normalize-preferences preferences)]
           [found (map (lambda (p) (%place 'routes:plan! p)) places)]
           [points (map (lambda (f) (%point-of 'routes:plan! (car f) (cdr f))) found)])
      ;; The downloads are made before the stretches are asked for, so
      ;; nothing fails for want of them.
      (when (and fetch? (not (eq? sport 'hand)))
        (brouter:fetch! (brouter:needs (map point-position points))))
      (%change! (with-state (empty-state sport preferences)
                  'points points 'legs (map (lambda (p) 'routed) (cdr points))))
      (when fetch? (retry!))
      (wait)
      (summary))))

;;; GPX

(define (%anchors line)
  (let ([positions (vector-map (lambda (p) (cons (vector-ref p 0) (vector-ref p 1))) line)])
    (let try ([tolerance 100])
      (let ([kept (simplify positions tolerance)])
        (if (> (length kept) 40) (try (* 2 tolerance)) kept)))))

;; The waypoints within 250 m of the line, as pairs of the index of its
;; nearest point not yet taken and the waypoint. A point planned that far
;; from any way is accepted, so an exported one must come back.
(define (%on-line line waypoints)
  (let loop ([waypoints waypoints] [taken '()])
    (if (null? waypoints)
        (reverse taken)
        (let* ([w (car waypoints)] [at (cons (vector-ref w 0) (vector-ref w 1))])
          (let find ([i 0] [best #f] [most 250.0])
            (if (< i (vector-length line))
                (let ([d (brouter:distance at (cons (vector-ref (vector-ref line i) 0) (vector-ref (vector-ref line i) 1)))])
                  (if (and (< d most) (not (assv i taken)))
                      (find (+ i 1) i d)
                      (find (+ i 1) best most)))
                (loop (cdr waypoints) (if best (cons (cons best w) taken) taken))))))))

(define (%filled-heights line)
  (let* ([n (vector-length line)]
         [longitude (make-flvector n)] [latitude (make-flvector n)] [height (make-flvector n)])
    (do ([i 0 (+ i 1)]) ((= i n))
      (let ([p (vector-ref line i)])
        (flvector-set! longitude i (vector-ref p 0))
        (flvector-set! latitude i (vector-ref p 1))
        (flvector-set! height i (vector-ref p 2))))
    (when (exists (lambda (p) (flnan? (vector-ref p 2))) (vector->list line))
      (let ([ground (routes/terrain:heights longitude latitude)])
        (do ([i 0 (+ i 1)]) ((= i n))
          (when (flnan? (flvector-ref height i)) (flvector-set! height i (flvector-ref ground i))))))
    (values longitude latitude height)))

(define (%slice v from to)
  (let ([out (make-flvector (+ 1 (- to from)))])
    (do ([i from (+ i 1)]) ((> i to) out)
      (flvector-set! out (- i from) (flvector-ref v i)))))

(define (%sport-of type)
  (let ([sport (and type (string->symbol (string-downcase type)))])
    (if (memq sport sports) sport (state-sport %state))))

(define (%imported data)
  (let* ([line (list->vector (gpx-line data))]
         [state (empty-state (%sport-of (gpx-type data)) (state-preferences %state))]
         [state (with-state state 'name (gpx-name data) 'notes (gpx-notes data))]
         [waypoints (gpx-waypoints data)])
    (if (< (vector-length line) 2)
        (let ([points (map (lambda (w) (point (position (vector-ref w 0) (vector-ref w 1)) (vector-ref w 2) (vector-ref w 3)))
                        waypoints)])
          (with-state state 'points points 'legs (map (lambda (p) 'routed) (if (null? points) '() (cdr points)))))
        (let*-values ([(named) (%on-line line waypoints)]
                      [(indices) (let unique ([sorted (list-sort < (append (list 0 (- (vector-length line) 1)) (map car named) (%anchors line)))])
                                   (cond [(null? (cdr sorted)) sorted]
                                         [(= (car sorted) (cadr sorted)) (unique (cdr sorted))]
                                         [else (cons (car sorted) (unique (cdr sorted)))]))]
                      [(longitude latitude height) (%filled-heights line)])
          (with-state state
            'points (map (lambda (i)
                           (let ([w (cond [(assv i named) => cdr] [else #f])])
                             (if w
                                 (point (position (vector-ref w 0) (vector-ref w 1)) (vector-ref w 2) (vector-ref w 3))
                                 (point (position (flvector-ref longitude i) (flvector-ref latitude i)) #f #f))))
                      indices)
            'legs (map (lambda (from to)
                         (%keep-line! (%slice longitude from to) (%slice latitude from to) (%slice height from to)
                           (make-vector (+ 1 (- to from)) '())))
                    (list-head indices (- (length indices) 1)) (cdr indices)))))))

(define (%read-bytes path)
  (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

(define (import-gpx! path)
  "Makes the GPX file at PATH the route being planned, its line kept as it came with points found on it, and its waypoints beside the line naming points where the file puts them; one undo brings back the route before."
  (%ensure!)
  (let ([data (read-gpx (%read-bytes path))])
    (%change! (%imported data))
    (when (exists (lambda (p) (eq? p 'routed)) (state-legs %state)) (wait))))

(define (%line)
  (let loop ([results (%results-of %state)] [out '()])
    (if (null? results)
        (reverse out)
        (let ([longitude (vector-ref (car results) 1)]
              [latitude (vector-ref (car results) 2)]
              [height (vector-ref (car results) 3)])
          (let take ([i 0] [out out])
            (if (< i (flvector-length longitude))
                (let ([p (vector (flvector-ref longitude i) (flvector-ref latitude i) (flvector-ref height i))])
                  (take (+ i 1)
                    (if (and (= i 0) (pair? out) (= (vector-ref (car out) 0) (vector-ref p 0)) (= (vector-ref (car out) 1) (vector-ref p 1)))
                        out
                        (cons p out))))
                (loop (cdr results) out)))))))

(define (export-gpx! path)
  "Writes the route to PATH as GPX: its line with heights, as a track or, by routes:gpx-as, a route, and its named points."
  (%ensure!)
  (wait)
  (unless (for-all %done? (%results-of %state))
    (errorf 'routes:export-gpx! "some stretches have no way, so the line is not whole"))
  (let ([text (gpx-text (or (state-name %state) (%default-name)) (state-notes %state)
                (symbol->string (state-sport %state)) (%line)
                (filter values
                  (map (lambda (p)
                         (and (or (point-name p) (point-note p))
                              (let ([at (point-position p)]) (vector (car at) (cdr at) (point-name p) (point-note p)))))
                    (state-points %state)))
                (gpx-as))]
        [temporary (string-append path ".new")])
    (call-with-port (open-file-output-port temporary (file-options no-fail) (buffer-mode block) (make-transcoder (utf-8-codec)))
      (lambda (p) (put-string p text)))
    (rename-file temporary path)))
