#!tuna
(plugin (routes model))
(import (brouter) (options) (hooks) (saved) (activities text)
        (routes state) (routes figures) (routes geometry) (routes coordinates) (routes gpx)
        (routes store) (routes terrain) (routes search))

;; The procedures are called in a task on the main thread, where brouter's
;; work; those that wait pause it.

(define %self (current-owner))

(options:define-option speeds default-speeds
  (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (memq (car e) sports) (real? (cdr e)) (> (cdr e) 0))) v)))
  "The speed on the flat in km/h that times are worked out from, for each sport.")

(options:define-option gpx-as 'track (lambda (v) (memq v '(track route)))
  "Whether routes/model:export-gpx! writes the line as a track or as a route.")

(hooks:define-hook changed
  "Called after the route being planned changes, with route when a gesture changed it and stretches when a stretch was worked out.")

;; A speed set on the screen, which outlives a restart, over the option's.
(saved:define-saved chosen-speeds '() (lambda (v) (and (list? v) (for-all (lambda (e) (and (pair? e) (memq (car e) sports) (real? (cdr e)) (> (cdr e) 0))) v))))

;;; The draft

(define %state #f)
(define %undo '())
(define %redo '())
;; The history is written with the draft at every gesture.
(define %undo-limit 50)

;; What each stretch key came to: #(done longitude latitude height tags
;; neighbours), or #(failed reason end metres nearest message).
(define %results (make-hashtable string-hash string=?))
(define %working (make-hashtable string-hash string=?))

(define (%done? result) (and result (eq? (vector-ref result 0) 'done)))

(define (%ensure!)
  (unless %state
    (let ([state (or (routes/store:draft)
                     (empty-state 'hiking (brouter:normalize-preferences '())))]
          [undo (routes/store:draft-undo)]
          [kept (routes/store:stretches)])
      (set! %state state)
      (set! %undo undo)
      (let ([keys (apply append (map stretch-keys (cons state undo)))])
        (for-each (lambda (entry)
                    (if (member (car entry) keys) (hashtable-set! %results (car entry) (cdr entry))))
          kept)
        (routes/store:delete-stretches! (filter (lambda (key) (not (member key keys))) (map car kept))))
      (%schedule!))))

(define (%change! state)
  ;; Emptying an empty route is no gesture, though it starts a new lineage.
  (unless (equal? (with-state state 'lineage #f) (with-state %state 'lineage #f))
    (set! %undo (cons %state (if (< (length %undo) %undo-limit) %undo (list-head %undo (- %undo-limit 1)))))
    (set! %redo '())
    (%show! state)))

(define (%show! state)
  (set! %state state)
  (routes/store:write-draft! state %undo)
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

(define (%failed reason detail message)
  (vector 'failed reason detail message))

(define (%far-end end position)
  (let ([nearest (guard (c [(brouter:failed? c) #f]) (brouter:nearest position))])
    (list end (and nearest (brouter:distance position nearest)) nearest)))

;; The engine names only the first end it cannot match, so after a refused
;; start the other end is asked about as the start of the way back.
(define (%unmatched? from to sport preferences)
  (guard (c [(brouter:failed? c) (eq? (brouter:failed-reason c) 'far-from)])
    (brouter:route from to sport preferences)
    #f))

(define (%work leg from to sport preferences)
  (guard (c [(brouter:failed? c)
             (let ([reason (brouter:failed-reason c)])
               (case reason
                 [(far-from far-to)
                  (let ([ends (cond
                                [(eq? reason 'far-to) (list (%far-end 'to to))]
                                [(%unmatched? to from sport preferences) (list (%far-end 'from from) (%far-end 'to to))]
                                [else (list (%far-end 'from from))])])
                    (%failed 'far ends "No way is near this point"))]
                 ;; What is wanted can be more than the positions tell.
                 [(missing) (%failed reason (brouter:failed-detail c) (condition-message c))]
                 [else (%failed reason #f (condition-message c))]))]
            [(and (not (cancelled? c)) (not (warning-only? c)))
             (%failed 'engine #f (%reason-of c))])
    (cond
      [(or (eq? leg 'straight) (eq? sport 'hand)) (%straight from to)]
      [(given? leg) (%failed 'engine #f "The line kept for this stretch is gone")]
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

(define (%straight-leg? state i)
  (or (eq? (list-ref (state-legs state) i) 'straight) (eq? (state-sport state) 'hand)))

;; A straight stretch made while the terrain tiles could not be had lacks
;; heights, so it is made again.
(define (%unheighted? state i result)
  (and (%done? result) (%straight-leg? state i)
       (let ([height (vector-ref result 3)])
         (let loop ([k 0])
           (and (< k (flvector-length height))
                (or (flnan? (flvector-ref height k)) (loop (+ k 1))))))))

(define (%schedule!)
  (let loop ([keys (stretch-keys %state)] [i 0])
    (unless (null? keys)
      (let* ([key (car keys)] [result (hashtable-ref %results key #f)])
        (unless (or (hashtable-contains? %working key) (and result (not (%unheighted? %state i result))))
          (let-values ([(from to) (stretch-ends %state i)])
            (%start! key (list-ref (state-legs %state) i) from to (state-sport %state) (state-preferences %state)))))
      (loop (cdr keys) (+ i 1)))))

(define (%await state-of)
  (let loop ()
    (let ([task (exists (lambda (key) (hashtable-ref %working key #f)) (stretch-keys (state-of)))])
      (when task
        (join-task task)
        (loop)))))

;; A line already had is the one the user saw when he asked, whatever
;; replaces it during the wait.
(define (%settled state)
  (let ([had (map (lambda (key) (and (not (hashtable-ref %working key #f)) (hashtable-ref %results key #f)))
               (stretch-keys state))])
    (%await (lambda () state))
    (map (lambda (had key) (if (%done? had) had (hashtable-ref %results key #f))) had (stretch-keys state))))

(define (wait)
  "Pauses the task until every stretch of the route is worked out or has failed."
  (%ensure!)
  (%await (lambda () %state)))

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

(define (%union-needs needs more)
  (fold-left
    (lambda (needs need)
      (if (exists (lambda (n) (equal? (brouter:need-name n) (brouter:need-name need))) needs)
          needs
          (append needs (list need))))
    needs more))

(define (neighbour-needs)
  "Returns a need for each map area beside the ways of the route that is not on disk: ways near its edge may be passed over without it."
  (%ensure!)
  (let ([table (make-hashtable string-hash string=?)])
    (for-each (lambda (result)
                (when (%done? result)
                  (for-each (lambda (name) (hashtable-set! table name #t)) (vector-ref result 5))))
      (%results-of %state))
    (brouter:area-needs (list-sort string<? (vector->list (hashtable-keys table))))))

(define (needs)
  "Returns what there is to download for the route: what its ways cannot be worked out without, as brouter:needs does, and the map areas beside them."
  (%ensure!)
  (fold-left %union-needs
    (brouter:needs (%routed-positions))
    (cons (neighbour-needs)
      (map (lambda (result)
             (if (and result (not (%done? result)) (eq? (vector-ref result 1) 'missing)) (vector-ref result 2) '()))
        (%results-of %state)))))

;; Not in %working, so the old line shows until there is another.
(define (%rework! key from to sport preferences)
  (call-as-owner %self
    (lambda ()
      (spawn-task
        (lambda (restore)
          (let ([result (%work 'routed from to sport preferences)])
            (when (%done? result)
              (hashtable-set! %results key result)
              (routes/store:write-stretch! key result)
              (changed 'stretches))))))))

(define (downloaded! needed)
  "Works out again, after NEEDED was downloaded, what failed and the stretches of the route beside its map areas, each keeping its line until there is a new one."
  (%ensure!)
  (let ([names (map brouter:need-name (filter (lambda (need) (eq? (brouter:need-kind need) 'area)) needed))])
    (retry!)
    (let loop ([keys (stretch-keys %state)] [i 0])
      (unless (null? keys)
        (let ([result (hashtable-ref %results (car keys) #f)])
          (when (and (%done? result) (exists (lambda (name) (member name names)) (vector-ref result 5)))
            (let-values ([(from to) (stretch-ends %state i)])
              (%rework! (car keys) from to (state-sport %state) (state-preferences %state)))))
        (loop (cdr keys) (+ i 1))))))

(define (fetch! . needed)
  "Downloads NEEDED, or what routes/model:needs returns, and works out what it was wanted for; call it once the user has agreed."
  (let ([needed (if (pair? needed) (car needed) (needs))])
    (brouter:fetch! needed)
    (downloaded! needed)))

;;; Reading the route

(define (%results-of state)
  (map (lambda (key) (hashtable-ref %results key #f)) (stretch-keys state)))

(define (%length-of result)
  (if (%done? result) (line-length (vector-ref result 1) (vector-ref result 2)) 0.0))

;; Each reader takes the id of a saved route, which it reads as it was saved
;; without touching the route being planned, or #f for that one.
(define (%reading who id)
  (%ensure!)
  (if id
      (let ([route (and (fixnum? id) (routes/store:load-route id))])
        (unless route (assertion-violation who "not a saved route's id" id))
        (let ([state (with-state (car route) 'id id 'name (cdr (assq 'name (routes/store:summary id))))])
          (values state
            (map (lambda (key)
                   (cond [(assoc key (cdr route)) => cdr]
                         ;; Else the page would say it is being worked out.
                         [else (%failed 'unsaved #f "It had none when the route was saved")]))
              (stretch-keys state)))))
      (values %state (%results-of %state))))

(define (speed sport)
  "Returns the speed on the flat in km/h that the times of SPORT are worked out from."
  (unless (memq sport sports) (assertion-violation 'routes/model:speed "not a sport" sport))
  (cond [(assq sport (chosen-speeds)) => cdr]
        [(assq sport (speeds)) => cdr]
        [else (cdr (assq sport default-speeds))]))

(define (set-speed! sport kmh)
  "Keeps KMH as the speed on the flat of SPORT, over routes/model:speeds."
  (unless (memq sport sports) (assertion-violation 'routes/model:set-speed! "not a sport" sport))
  (unless (and (real? kmh) (> kmh 0)) (assertion-violation 'routes/model:set-speed! "not a speed" kmh))
  (saved:set! chosen-speeds (cons (cons sport (inexact kmh)) (remp (lambda (e) (eq? (car e) sport)) (chosen-speeds))))
  (changed 'stretches))

;; How many metres more than the straight line the stretch I takes, when that is
;; far round, else #f.
(define (%detour-more state results i)
  (let ([result (list-ref results i)])
    (and (%done? result)
         (eq? (list-ref (state-legs state) i) 'routed)
         (let-values ([(from to) (stretch-ends state i)])
           (let ([length (%length-of result)] [straight (brouter:distance from to)])
             (and (> length 1000) (> length (* 3 straight)) (- length straight)))))))

;; A trail limit can send a way far round rather than fail, which nothing else
;; tells.
(define (%detours state results)
  (let ([trail (cdr (assq 'trail (state-preferences state)))])
    (if (and (memq (state-sport state) '(hiking running)) (< trail 6))
        (let loop ([rest results] [i 0] [at 0.0] [out '()])
          (if (null? rest)
              (reverse out)
              (let ([length (%length-of (car rest))] [more (%detour-more state results i)])
                (loop (cdr rest) (+ i 1) (+ at length)
                  (if more
                      (cons (list (cons 'kind 'detour) (cons 'text "A long way round")
                                  (cons 'because (format "trails above T~a left out" trail))
                                  (cons 'at at) (cons 'length length) (cons 'more more))
                        out)
                      out)))))
        '())))

(define (%figures state results)
  (let* ([figures (route-figures (state-sport state) (state-preferences state) (speed (state-sport state)) results)]
         [far (filter (lambda (p) (cdr (assq 'far p))) (%points-of state results))])
    (append
      (map (lambda (entry)
             (if (eq? (car entry) 'warnings)
                 (cons 'warnings
                   (append (cdr entry) (%detours state results)
                     (map (lambda (p)
                            (list (cons 'kind 'far) (cons 'text "No way is near a point")
                                  (cons 'at (cdr (assq 'at p))) (cons 'length (cdr (assq 'far p)))))
                       far)))
                 entry))
        figures)
      (list (cons 'waiting (length (filter not results)))
            (cons 'failed (length (filter (lambda (r) (and r (not (%done? r)))) results)))))))

(define (figures . id)
  "Returns the figures of the route, or of the saved route ID: an association list, distance, climb, descent, highest, lowest and time in metres and seconds, the lengths by slope, surface, way and grade, the warnings, and how many stretches are still being worked out or failed, which the figures leave out."
  (let-values ([(state results) (%reading 'routes/model:figures (and (pair? id) (car id)))])
    (%figures state results)))

(define (profile . id)
  "Returns the samples along the worked out stretches of the route, or of the saved route ID: an association list of vectors with an entry for each point, the distance along, longitude, latitude, height, slope, surface, way, grade, tags, stretch and run."
  (let-values ([(state results) (%reading 'routes/model:profile (and (pair? id) (car id)))])
    (route-profile (state-sport state) results)))

(define (%stretches-of state results)
  (map (lambda (leg result)
         (list (cons 'kind (cond [(given? leg) 'given] [(eq? leg 'straight) 'straight] [(eq? (state-sport state) 'hand) 'straight] [else 'routed]))
               (cons 'state (cond [(not result) 'working] [(%done? result) 'done] [else 'failed]))
               (cons 'reason (and result (not (%done? result)) (vector-ref result 1)))
               (cons 'message (and result (not (%done? result)) (vector-ref result 3)))
               (cons 'line (if (%done? result)
                               (let ([longitude (vector-ref result 1)] [latitude (vector-ref result 2)])
                                 (map (lambda (i) (cons (flvector-ref longitude i) (flvector-ref latitude i)))
                                   (iota (flvector-length longitude))))
                               '()))
               (cons 'length (%length-of result))))
    (state-legs state) results))

(define (stretches . id)
  "Returns the stretches of the route, or of the saved route ID, each an association list: its kind, routed, straight or given; its state, done, working or failed; the reason and message of a failure; its line, a list of (longitude . latitude); and its length in metres."
  (let-values ([(state results) (%reading 'routes/model:stretches (and (pair? id) (car id)))])
    (%stretches-of state results)))

;; A failure at either end of a stretch is its point's.
(define (%far-at i results)
  (exists (lambda (k end)
            (and (>= k 0) (< k (length results))
                 (let ([r (list-ref results k)])
                   (and r (not (%done? r)) (eq? (vector-ref r 1) 'far) (assq end (vector-ref r 2))))))
    (list (- i 1) i) '(to from)))

(define (%points-of state results)
  (let loop ([points (state-points state)] [i 0] [at 0.0] [out '()])
    (if (null? points)
        (reverse out)
        (let ([p (car points)] [far (%far-at i results)])
          (loop (cdr points) (+ i 1)
            (+ at (if (< i (length results)) (%length-of (list-ref results i)) 0.0))
            (cons (list (cons 'position (point-position p)) (cons 'name (point-name p)) (cons 'note (point-note p))
                        (cons 'end (and (point-end? p) (null? (cdr (state-points state)))))
                        (cons 'far (and far (or (cadr far) +inf.0)))
                        (cons 'nearest (and far (caddr far)))
                        (cons 'at at))
              out))))))

(define (points . id)
  "Returns the points of the route, or of the saved route ID, each an association list: its position, name and note, end, whether it is the only point and was chosen as the destination, how far in metres it is from any way or #f, the nearest position on a way, and the distance along the route to it."
  (let-values ([(state results) (%reading 'routes/model:points (and (pair? id) (car id)))])
    (%points-of state results)))

(define (%title state results)
  (cond [(state-name state)]
        [(< (length (state-points state)) 2) "New route"]
        [else (%default-name state results)]))

(define (%need-alist need)
  (list (cons 'kind (brouter:need-kind need)) (cons 'name (brouter:need-name need))
        (cons 'title (brouter:need-title need)) (cons 'size (brouter:need-size need))
        (cons 'server (brouter:need-server need))))

;; A route deleted since is no longer what the one being planned is saved as,
;; though it keeps the id for a restore.
(define (%saved-id state)
  (let ([id (state-id state)])
    (and id (routes/store:saved-route? id) id)))

(define (summary . id)
  "Returns the route being planned, or the saved route ID, an association list of its title, name, sport, preferences, notes, saved id, points and figures, with what there is to download, needs, and of that the map areas beside its ways, nearby."
  (let-values ([(state results) (%reading 'routes/model:summary (and (pair? id) (car id)))])
    (append
      (list (cons 'title (%title state results)) (cons 'name (state-name state)) (cons 'sport (state-sport state))
            (cons 'preferences (state-preferences state)) (cons 'notes (state-notes state))
            (cons 'id (%saved-id state)) (cons 'points (%points-of state results)))
      (%figures state results)
      (let ([saved? (and (pair? id) (car id))])
        (list (cons 'needs (if saved? '() (map %need-alist (needs))))
              (cons 'nearby (if saved? '() (map %need-alist (neighbour-needs)))))))))

(define (%same-line? a b)
  (and (equal? (vector-ref a 1) (vector-ref b 1)) (equal? (vector-ref a 2) (vector-ref b 2))))

(define (%shape state) (with-state state 'id #f 'name #f 'lineage #f))

(define (%as-saved? route)
  (and (equal? (%shape (car route)) (%shape %state))
       ;; A rename leaves the name in the saved state as it was.
       (equal? (state-name %state) (cdr (assq 'name (routes/store:summary (state-id %state)))))
       ;; The same points can be drawn anew, as after a download beside the route.
       (for-all (lambda (key result)
                  (or (not (%done? result))
                      (cond [(assoc key (cdr route)) => (lambda (kept) (%same-line? (cdr kept) result))]
                            [else #f])))
         (stretch-keys %state) (%results-of %state))))

(define (draft-changed?)
  "Returns whether the route being planned has points and is not as saved."
  (%ensure!)
  (and (pair? (state-points %state))
       (let ([route (and (state-id %state) (routes/store:load-route (state-id %state)))])
         (not (and route (%as-saved? route))))))

(define (draft-deleted?)
  "Returns whether the route being planned is as a saved route since deleted."
  (%ensure!)
  (let ([route (and (state-id %state) (routes/store:load-deleted-route (state-id %state)))])
    (and route (%as-saved? route))))

;;; Gestures

(define (%check-index who i items)
  (unless (and (fixnum? i) (< -1 i (length items)))
    (assertion-violation who "not an index" i (length items))))

(define (%check-position who v)
  (unless (and (pair? v) (real? (car v)) (real? (cdr v)) (<= -180 (car v) 180) (<= -90 (cdr v) 90))
    (assertion-violation who "not a (longitude . latitude)" v)))

(define (%check-text who v)
  (unless (or (not v) (string? v)) (assertion-violation who "neither a string nor #f" v)))

(define (found name)
  "Marks NAME, a string or #f, as one a search or the map gave, to pass as a new point's name: moving the point takes it away."
  (%check-text 'routes/model:found name)
  (and name (make-found-name name)))

(define (%point-of who at name)
  (%check-position who at)
  (unless (found-name? name) (%check-text who name))
  (point (position (car at) (cdr at)) name #f))

(define (add-point! at . rest)
  "Adds a point at the (longitude . latitude) AT at the end of the route: in a loop before it returns to the start, and before a destination chosen first. A name, or #f, may follow, and then whether the way to it is a straight line."
  (%ensure!)
  (%change! (extend %state (%point-of 'routes/model:add-point! at (and (pair? rest) (car rest)))
              (and (pair? rest) (pair? (cdr rest)) (cadr rest) #t))))

(define (add-end! at . name)
  "Adds the (longitude . latitude) AT as the destination of a route with no start yet: the next point added goes before it."
  (%ensure!)
  (let ([p (%point-of 'routes/model:add-end! at (and (pair? name) (car name)))])
    (%change! (append-point %state (if (null? (state-points %state)) (point-ending p) p) #f))))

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

(define (%nearest-stretch at)
  (let loop ([i 1] [best 0] [most (%distance-to-stretch at 0)])
    (if (< i (length (state-legs %state)))
        (let ([d (%distance-to-stretch at i)])
          (if (< d most) (loop (+ i 1) i d) (loop (+ i 1) best most)))
        best)))

(define (insert-point! at . rest)
  "Puts a point at the (longitude . latitude) AT into the stretch nearest to it, or at the end of a route of fewer than two points. A name, or #f, may follow, and then the index of the stretch to put it into instead."
  (%ensure!)
  (let* ([p (%point-of 'routes/model:insert-point! at (and (pair? rest) (car rest)))]
         [stretch (and (pair? rest) (pair? (cdr rest)) (cadr rest))]
         [n (length (state-legs %state))])
    (when stretch (%check-index 'routes/model:insert-point! stretch (state-legs %state)))
    (%change! (if (= n 0)
                  (append-point %state p #f)
                  (insert-point %state (+ (or stretch (%nearest-stretch at)) 1) p)))))

(define (add-start! at . name)
  "Makes the (longitude . latitude) AT the start of the route; a loop takes it on the stretch nearest to it and starts there."
  (%ensure!)
  (let ([p (%point-of 'routes/model:add-start! at (and (pair? name) (car name)))]
        [points (state-points %state)])
    (%change!
      (if (and (> (length points) 2) (equal? (point-position (car points)) (point-position (car (last-pair points)))))
          (let ([i (+ (%nearest-stretch at) 1)])
            (set-start (insert-point %state i p) i))
          (insert-point %state 0 p)))))

(define (move-point! i at)
  "Moves the point I to the (longitude . latitude) AT."
  (%ensure!)
  (%check-index 'routes/model:move-point! i (state-points %state))
  (%check-position 'routes/model:move-point! at)
  (%change! (move-point %state i (position (car at) (cdr at)))))

(define (snap-point! i)
  "Moves the point I, which is far from any way, to the nearest one."
  (%ensure!)
  (%check-index 'routes/model:snap-point! i (state-points %state))
  (let ([nearest (cdr (assq 'nearest (list-ref (points) i)))])
    (when nearest (move-point! i nearest))))

(define (snap-points!)
  "Moves every point that is far from any way to the nearest one, in one gesture."
  (%ensure!)
  (let* ([points (points)]
         [state (fold-left (lambda (state p i)
                             (let ([nearest (and (cdr (assq 'far p)) (cdr (assq 'nearest p)))])
                               (if nearest (move-point state i (position (car nearest) (cdr nearest))) state)))
                  %state points (iota (length points)))])
    (unless (eq? state %state) (%change! state))))

(define (delete-points! indices)
  "Deletes the points at INDICES in one gesture."
  (%ensure!)
  (for-each (lambda (i) (%check-index 'routes/model:delete-points! i (state-points %state))) indices)
  (%change! (delete-points %state indices)))

(define (delete-point! i)
  "Deletes the point I; its neighbours are joined."
  (delete-points! (list i)))

(define (reorder-point! from to)
  "Moves the point FROM to the place TO in the order of the route."
  (%ensure!)
  (%check-index 'routes/model:reorder-point! from (state-points %state))
  (%check-index 'routes/model:reorder-point! to (state-points %state))
  (%change! (reorder-point %state from to)))

(define (%with-point i change)
  (let ([points (state-points %state)])
    (with-state %state 'points (map (lambda (p k) (if (= k i) (change p) p)) points (iota (length points))))))

(define (name-point! i name)
  "Names the point I, or unnames it when NAME is #f."
  (%ensure!)
  (%check-index 'routes/model:name-point! i (state-points %state))
  (%check-text 'routes/model:name-point! name)
  (%change! (%with-point i (lambda (p) (point-with p name (point-note p))))))

(define (note-point! i note)
  "Sets the note of the point I, or takes it away when NOTE is #f."
  (%ensure!)
  (%check-index 'routes/model:note-point! i (state-points %state))
  (%check-text 'routes/model:note-point! note)
  (%change! (%with-point i (lambda (p) (point-with p (point-name p) note)))))

(define (describe-point! i name note)
  "Names the point I and sets its note in one gesture; #f takes either away."
  (%ensure!)
  (%check-index 'routes/model:describe-point! i (state-points %state))
  (%check-text 'routes/model:describe-point! name)
  (%check-text 'routes/model:describe-point! note)
  (%change! (%with-point i (lambda (p) (point-with p name note)))))

(define (set-name! name)
  "Names the route."
  (%ensure!)
  (%check-text 'routes/model:set-name! name)
  (%change! (with-state %state 'name name)))

(define (set-notes! notes)
  "Sets the notes of the route."
  (%ensure!)
  (%check-text 'routes/model:set-notes! notes)
  (%change! (with-state %state 'notes notes)))

(define (set-straight! i straight?)
  "Makes the stretch I, or each stretch of a list I, straight, or follow ways when STRAIGHT? is #f, in one gesture."
  (%ensure!)
  (let ([stretches (if (list? i) i (list i))])
    (for-each (lambda (i) (%check-index 'routes/model:set-straight! i (state-legs %state))) stretches)
    (%change! (fold-left (lambda (state i) (set-straight state i straight?)) %state stretches))))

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
  "Comes back to the start the way the route went, unless it returns there already."
  (%ensure!)
  (%change! (out-and-back %state %flip)))

(define (set-start! i)
  "Begins a loop at its point I."
  (%ensure!)
  (%check-index 'routes/model:set-start! i (state-points %state))
  (%change! (set-start %state i)))

(define (clear!)
  "Empties the route, keeping its sport and preferences."
  (%ensure!)
  (%change! (empty-state (state-sport %state) (state-preferences %state))))

(define (set-sport! sport)
  "Sets the sport, one of hiking, running, cycling, road, gravel, mtb and hand, and works the route out again."
  (%ensure!)
  (unless (memq sport sports) (assertion-violation 'routes/model:set-sport! "not a sport" sport))
  (%change! (with-state %state 'sport sport)))

(define (set-preferences! preferences)
  "Sets the preferences, an association list that brouter:normalize-preferences accepts, and works the route out again."
  (%ensure!)
  (%change! (with-state %state 'preferences (brouter:normalize-preferences preferences))))

;;; Keeping

(define %sport-labels
  '((hiking . "Hike") (running . "Run") (cycling . "Ride") (road . "Road ride") (gravel . "Gravel ride")
    (mtb . "Mountain bike ride") (hand . "Route")))

(define (%default-name state results)
  (let* ([points (state-points state)]
         [first (and (pair? points) (point-name (car points)))]
         [last (and (pair? points) (point-name (car (last-pair points))))])
    (cond
      [(and first last (not (string=? first last))) (string-append first " to " last)]
      [(or first last (exists point-name points))
       => (lambda (name) (format "~a by ~a" (cdr (assq (state-sport state) %sport-labels)) name))]
      [else
       (let ([metres (fold-left (lambda (sum r) (+ sum (%length-of r))) 0.0 results)]
             [sport (cdr (assq (state-sport state) %sport-labels))])
         (cond
           [(not (zero? metres)) (format "~a of ~a" sport (activities/text:distance metres))]
           ;; Points no way joins are a route still, not a new one.
           [(and (for-all values results) (exists (lambda (r) (not (%done? r))) results))
            (format "~a with no way yet" sport)]
           [else "New route"]))])))

;; Saving is no gesture: the draft, and every state undo can return to,
;; learn the id it was saved under. WAS is the state as saved; a route that
;; only shares its id, such as an unsaved one made since, keeps its own.
(define (%saved-as! was id name)
  (let* ([same? (lambda (s) (and (equal? (state-lineage s) (state-lineage was)) (equal? (state-id s) (state-id was))))]
         [rename (lambda (s) (if (same? s) (with-state s 'id id) s))])
    (when (same? %state)
      (set! %state
        (with-state %state 'id id
          'name (if (equal? (state-name %state) (state-name was)) name (state-name %state)))))
    (set! %undo (map rename %undo))
    (set! %redo (map rename %redo))
    (routes/store:write-draft! %state %undo)
    (changed 'route)))

;; STATE is what was asked to be saved: gestures made while its stretches are
;; waited for stay in the draft.
(define (%save! state id name)
  (when (null? (state-points state))
    (errorf 'routes/model:save! "there is nothing to save: the route has no points"))
  (let* ([results (%settled state)]
         [name (or name (state-name state) (%default-name state results))]
         [figures (%figures state results)]
         [kept (filter values
                 (map (lambda (key result) (and (%done? result) (cons key result))) (stretch-keys state) results))]
         [saved (routes/store:save-route! id name (state-sport state)
                  (cdr (assq 'distance figures)) (cdr (assq 'climb figures))
                  (with-state state 'name name) kept)])
    (%saved-as! state saved name)
    saved))

(define (save!)
  "Saves the route over the one it was opened or saved as, or as a new one, and returns its id."
  (%ensure!)
  (%save! %state (state-id %state) #f))

(define (save-as! name)
  "Saves the route as a new one named NAME, and returns its id."
  (%ensure!)
  (unless (string? name) (assertion-violation 'routes/model:save-as! "not a string" name))
  (%save! %state #f name))

(define (saved)
  "Returns the saved routes, newest first, each an association list of id, name, sport, distance, climb, created and changed."
  (routes/store:summaries #f))

(define (deleted)
  "Returns the deleted routes that routes/model:restore! brings back."
  (routes/store:summaries #t))

(define (%check-saved who id)
  (unless (and (fixnum? id) (routes/store:summary id)) (assertion-violation who "not a saved route's id" id)))

(define (open! id)
  "Makes the saved route ID the route being planned, its lines as they were saved."
  (%ensure!)
  (%check-saved 'routes/model:open! id)
  (let ([route (routes/store:load-route id)])
    (unless route (assertion-violation 'routes/model:open! "a deleted route" id))
    (for-each (lambda (entry)
                (hashtable-set! %results (car entry) (cdr entry))
                (routes/store:write-stretch! (car entry) (cdr entry)))
      (cdr route))
    (%change! (with-state (car route) 'id id 'name (cdr (assq 'name (routes/store:summary id)))))
    (%schedule!)))

(define (%heighten-saved! id)
  (let ([route (routes/store:load-route id)])
    (when route
      (let* ([state (car route)]
             [kept (cdr route)]
             [missing (let loop ([keys (stretch-keys state)] [i 0] [out '()])
                        (if (null? keys)
                            out
                            (let ([entry (assoc (car keys) kept)])
                              (loop (cdr keys) (+ i 1)
                                (if (and entry (%unheighted? state i (cdr entry))) (cons entry out) out)))))])
        (unless (null? missing)
          (call-as-owner %self
            (lambda ()
              (spawn-task
                (lambda (restore)
                  (let* ([heights (map (lambda (entry)
                                         (routes/terrain:heights (vector-ref (cdr entry) 1) (vector-ref (cdr entry) 2)))
                                    missing)]
                         ;; He may have saved over the route while the tiles were fetched.
                         [route (routes/store:load-route id)])
                    (when route
                      (let ([state (car route)] [kept (cdr route)])
                        (for-each (lambda (entry height)
                                    (cond [(assoc (car entry) kept)
                                           => (lambda (now)
                                                (when (%same-line? (cdr now) (cdr entry)) (vector-set! (cdr now) 3 height)))]))
                          missing heights)
                        (routes/store:write-heights! id
                          (cdr (assq 'climb (%figures state (map (lambda (key) (cond [(assoc key kept) => cdr] [else #f]))
                                                              (stretch-keys state)))))
                          kept)
                        (changed 'stretches)))))))))))))

(define (heighten! . id)
  "Fills in the heights that straight stretches of the route, or of the saved route ID, were made without; call it when the route is opened."
  (%ensure!)
  (if (and (pair? id) (car id))
      (%heighten-saved! (car id))
      (%schedule!)))

(define (rename! id name)
  "Names the saved route ID."
  (%ensure!)
  (%check-saved 'routes/model:rename! id)
  (unless (string? name) (assertion-violation 'routes/model:rename! "not a string" name))
  (routes/store:rename-route! id name)
  (if (equal? (state-id %state) id)
      (%saved-as! %state id name)
      (changed 'route)))

(define (copy-name name)
  "Returns NAME followed by copy, and by the first number from 2 where a saved route has that already."
  (let ([taken (map (lambda (route) (cdr (assq 'name route))) (saved))])
    (let next ([n 2] [copy (format "~a copy" name)])
      (if (member copy taken)
          (next (+ n 1) (format "~a copy ~a" name n))
          copy))))

(define (copy! id . name)
  "Copies the saved route ID as NAME, or as routes/model:copy-name makes one of its own, and returns the copy's id."
  (%check-saved 'routes/model:copy! id)
  (routes/store:copy-route! id (if (pair? name) (car name) (copy-name (cdr (assq 'name (routes/store:summary id)))))))

(define (delete! id)
  "Deletes the saved route ID; routes/model:restore! brings it back."
  (%check-saved 'routes/model:delete! id)
  (routes/store:set-deleted! id #t)
  (changed 'route))

(define (restore! id)
  "Brings the deleted route ID back."
  (%check-saved 'routes/model:restore! id)
  (routes/store:set-deleted! id #f)
  (changed 'route))

;;; Places

(define (height at)
  "Returns the height in metres of the ground at the (longitude . latitude) AT, or #f when it cannot be had."
  (%check-position 'routes/model:height at)
  (let ([h (flvector-ref (routes/terrain:heights (flvector (inexact (car at))) (flvector (inexact (cdr at)))) 0)])
    (and (not (nan? h)) h)))

(define (save-place! name at)
  "Keeps the (longitude . latitude) AT under NAME, to be found by it."
  (unless (string? name) (assertion-violation 'routes/model:save-place! "not a string" name))
  (%check-position 'routes/model:save-place! at)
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

(define (region at)
  "Returns the name of the state or country AT is in, asked of the search service, or #f."
  (routes/search:region at))

(define (search text . near)
  "Returns the places TEXT names, each an association list of name, detail, kind and position: the coordinates it writes, or else saved places holding it and what the search service finds, asked only here. Those found come nearest to NEAR first, a (longitude . latitude), or without one to the route's last point."
  (unless (string? text) (assertion-violation 'routes/model:search "not a string" text))
  (cond
    [(parse-coordinates text)
     => (lambda (at)
          ;; Says what was understood, since the order and signs are easy to mistake.
          (list (%found text (format "~,3f° ~a, ~,3f° ~a" (abs (cdr at)) (if (< (cdr at) 0) "S" "N")
                                (abs (car at)) (if (< (car at) 0) "W" "E"))
                  "coordinates" at)))]
    [else
     (append
       (map (lambda (p) (%found (car p) "" "saved" (cdr p)))
         (filter (lambda (p) (%contains? (car p) text)) (places)))
       (routes/search:photon text (or (and (pair? near) (car near)) (%near))))]))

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
  "Plans a route from the first of PLACES through the rest to the last, each a (longitude . latitude), coordinates or a place's name, waits for it, and returns routes/model:summary. SPORT and PREFERENCES follow, and then FETCH?, which downloads what is needed without asking; without it the summary's needs list what to ask for. The route replaces the one being planned, which one undo brings back."
  (%ensure!)
  (unless (and (list? places) (>= (length places) 2))
    (assertion-violation 'routes/model:plan! "not two places or more" places))
  (let* ([sport (if (pair? rest) (car rest) (state-sport %state))]
         [preferences (if (and (pair? rest) (pair? (cdr rest))) (cadr rest) '())]
         [fetch? (and (pair? rest) (pair? (cdr rest)) (pair? (cddr rest)) (caddr rest))])
    (unless (memq sport sports) (assertion-violation 'routes/model:plan! "not a sport" sport))
    (let* ([preferences (brouter:normalize-preferences preferences)]
           [found (map (lambda (p) (%place 'routes/model:plan! p)) places)]
           [points (map (lambda (f) (%point-of 'routes/model:plan! (car f) (cdr f))) found)])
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

;; A file this planner wrote gives its points back; another gets its line's
;; bends as points, and its waypoints as their names.
(define (%imported data)
  (let* ([line (list->vector (gpx-line data))]
         [state (empty-state (%sport-of (gpx-type data)) (state-preferences %state))]
         [state (with-state state 'name (gpx-name data) 'notes (gpx-notes data))]
         [waypoints (gpx-waypoints data)]
         [plan (gpx-plan data)])
    (define (waypoint-point w) (point (position (vector-ref w 0) (vector-ref w 1)) (vector-ref w 2) (vector-ref w 3)))
    (define (kept indices)
      (let-values ([(longitude latitude height) (%filled-heights line)])
        (map (lambda (from to)
               (%keep-line! (%slice longitude from to) (%slice latitude from to) (%slice height from to)
                 (make-vector (+ 1 (- to from)) '())))
          (list-head indices (- (length indices) 1)) (cdr indices))))
    (cond
      [plan
       (with-state state
         'points (map (lambda (p)
                        (let ([name (vector-ref p 2)])
                          (point (position (vector-ref p 0) (vector-ref p 1))
                            (if (and name (vector-ref p 4)) (make-found-name name) name)
                            (vector-ref p 3))))
                   plan)
         'legs (map (lambda (leg p) (if (vector-ref p 6) 'straight leg))
                 (kept (map (lambda (p) (vector-ref p 5)) plan))
                 (list-head plan (- (length plan) 1))))]
      [(< (vector-length line) 2)
       (let ([points (map waypoint-point waypoints)])
         (with-state state 'points points 'legs (map (lambda (p) 'routed) (if (null? points) '() (cdr points)))))]
      [else
       (let* ([named (%on-line line waypoints)]
              [indices (let unique ([sorted (list-sort < (append (list 0 (- (vector-length line) 1)) (map car named) (%anchors line)))])
                         (cond [(null? (cdr sorted)) sorted]
                               [(= (car sorted) (cadr sorted)) (unique (cdr sorted))]
                               [else (cons (car sorted) (unique (cdr sorted)))]))])
         (with-state state
           'points (map (lambda (i)
                          (let ([w (cond [(assv i named) => cdr] [else #f])]
                                [p (vector-ref line i)])
                            (if w
                                (waypoint-point w)
                                (point (position (vector-ref p 0) (vector-ref p 1)) #f #f))))
                     indices)
           'legs (kept indices)))])))

(define (%read-bytes path)
  (call-with-port (open-file-input-port path) (lambda (p) (let ([b (get-bytevector-all p)]) (if (eof-object? b) #vu8() b)))))

(define (import-gpx! path)
  "Makes the GPX file at PATH the route being planned, its line kept as it came; one undo brings back the route before. A file written here gives its planned points back; on another's line points are found, and its waypoints beside the line name points where the file puts them."
  (%ensure!)
  (let ([data (read-gpx (%read-bytes path))])
    (%change! (%imported data))
    (when (exists symbol? (state-legs %state)) (wait))))

;; The second value is where in the line each stretch begins, and then the
;; line's last place.
(define (%line results)
  (let loop ([results results] [out '()] [count 0] [begins '()])
    (if (null? results)
        (values (reverse out) (reverse (cons (- count 1) begins)))
        (let ([longitude (vector-ref (car results) 1)]
              [latitude (vector-ref (car results) 2)]
              [height (vector-ref (car results) 3)])
          (let take ([i 0] [out out] [count count] [begin #f])
            (if (< i (flvector-length longitude))
                (let ([p (vector (flvector-ref longitude i) (flvector-ref latitude i) (flvector-ref height i))])
                  (if (and (= i 0) (pair? out) (= (vector-ref (car out) 0) (vector-ref p 0)) (= (vector-ref (car out) 1) (vector-ref p 1)))
                      (take (+ i 1) out count (- count 1))
                      (take (+ i 1) (cons p out) (+ count 1) (or begin count))))
                (loop (cdr results) out count (cons begin begins))))))))

(define (%planned state begins)
  (if (null? (state-legs state))
      '()
      (map (lambda (p at leg)
             (let ([position (point-position p)])
               (vector (car position) (cdr position) (point-name p) (point-note p) (point-found? p) at (eq? leg 'straight))))
        (state-points state) begins (append (state-legs state) (list #f)))))

(define (%gpx state results)
  (and (for-all %done? results)
       (let-values ([(line begins) (%line results)])
         (gpx-text (%title state results) (state-notes state)
           (symbol->string (state-sport state)) line
           (filter values
             (map (lambda (p)
                    (and (or (point-name p) (point-note p))
                         (let ([at (point-position p)]) (vector (car at) (cdr at) (point-name p) (point-note p)))))
               (state-points state)))
           (%planned state begins)
           (gpx-as)))))

(define (gpx . id)
  "Returns the route, or the saved route ID, as GPX text: its line with heights, as a track or, by routes/model:gpx-as, a route, its named points as waypoints, and in an extension all its planned points; #f while a stretch has no way."
  (let-values ([(state results) (%reading 'routes/model:gpx (and (pair? id) (car id)))])
    (%gpx state results)))

(define (export-gpx! path . id)
  "Writes the route, or the saved route ID, to PATH as GPX, as routes/model:gpx returns it."
  (%ensure!)
  (let ([text (if (and (pair? id) (car id))
                  (apply gpx id)
                  ;; What was asked for, not what the draft is after the wait.
                  (let ([state %state]) (%gpx state (%settled state))))]
        [temporary (string-append path ".new")])
    (unless text (errorf 'routes/model:export-gpx! "some stretches have no way, so the line is not whole"))
    (call-with-port (open-file-output-port temporary (file-options no-fail) (buffer-mode block) (make-transcoder (utf-8-codec)))
      (lambda (p) (put-string p text)))
    (rename-file temporary path)))
