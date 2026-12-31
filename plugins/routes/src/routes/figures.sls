(library (routes figures)
  (export default-speeds route-profile route-figures
          slope-band slope-bands surface-groups way-groups)
  (import (chezscheme) (routes geometry) (only (activities figures) derive-recordings derived-figures))

  (define default-speeds
    '((hiking . 5.0) (running . 10.0) (cycling . 20.0) (road . 28.0) (gravel . 24.0) (mtb . 16.0) (hand . 5.0)))

  (define slope-bands '("Under 3%" "3 to 6%" "6 to 10%" "10 to 15%" "15 to 25%" "Over 25%" "Unknown"))

  (define surface-values
    '(("Paved" "asphalt" "concrete" "paved" "chipseal")
      ("Paving stones" "paving_stones" "sett" "cobblestone" "unhewn_cobblestone" "grass_paver")
      ("Compacted" "compacted" "fine_gravel")
      ("Gravel" "gravel" "pebblestone")
      ("Unpaved" "unpaved")
      ("Earth or sand" "ground" "dirt" "earth" "grass" "mud" "sand" "clay")
      ("Rock" "rock" "stone" "laterite")
      ("Boards" "wood" "metal")))

  (define surface-groups (append (map car surface-values) '("Unknown")))

  (define way-values
    '(("Path" "path" "bridleway" "via_ferrata")
      ("Track" "track")
      ("Cycleway" "cycleway")
      ("Footway" "footway" "pedestrian" "platform" "corridor")
      ("Steps" "steps")
      ("Quiet road" "residential" "living_street" "service" "unclassified" "busway")
      ("Road" "tertiary" "tertiary_link")
      ("Main road" "secondary" "primary" "trunk" "motorway" "secondary_link" "primary_link" "trunk_link" "motorway_link")))

  (define way-groups (append (map car way-values) '("Ferry" "Unknown")))

  (define foot-grades
    '(("T1" "hiking") ("T2" "mountain_hiking") ("T3" "demanding_mountain_hiking") ("T4" "alpine_hiking")
      ("T5" "demanding_alpine_hiking") ("T6" "difficult_alpine_hiking")))

  (define mtb-grades
    '(("S0" "0-" "0" "0+") ("S1" "1-" "1" "1+") ("S2" "2-" "2" "2+") ("S3" "3") ("S4" "4") ("S5" "5") ("S6" "6")))

  (define (%tag tags key) (cond [(assoc key tags) => cdr] [else #f]))

  (define (%group table value none)
    (cond [(and value (find (lambda (entry) (member value (cdr entry))) table)) => car] [else none]))

  (define (%surface tags) (%group surface-values (%tag tags "surface") "Unknown"))

  (define (%way tags)
    (if (equal? (%tag tags "route") "ferry") "Ferry" (%group way-values (%tag tags "highway") "Unknown")))

  (define (%grade sport tags)
    (if (eq? sport 'mtb)
        (%group mtb-grades (%tag tags "mtb:scale") "Not graded")
        (%group foot-grades (%tag tags "sac_scale") "Not graded")))

  (define (slope-band slope)
    (if slope
        (list-ref slope-bands (length (filter (lambda (edge) (>= (abs slope) edge)) '(0.03 0.06 0.1 0.15 0.25))))
        "Unknown"))

  (define (%known? x) (not (flnan? x)))

  ;; The points of every worked out stretch in order, one list entry each:
  ;; #(run stretch longitude latitude height tags), a run ending where a
  ;; stretch is missing.
  (define (%points results)
    (let loop ([results results] [stretch 0] [run 0] [broken? #t] [out '()])
      (if (null? results)
          (list->vector (reverse out))
          (let ([r (car results)])
            (if (not (and r (eq? (vector-ref r 0) 'done)))
                (loop (cdr results) (+ stretch 1) run #t out)
                (let ([lon (vector-ref r 1)] [lat (vector-ref r 2)] [height (vector-ref r 3)] [tags (vector-ref r 4)]
                      [run (if (and broken? (pair? out)) (+ run 1) run)])
                  (let take ([i (if broken? 0 1)] [out out])
                    (if (< i (flvector-length lon))
                        (take (+ i 1)
                          (cons (vector run stretch (flvector-ref lon i) (flvector-ref lat i) (flvector-ref height i)
                                  (if tags (vector-ref tags i) '()))
                            out))
                        (loop (cdr results) (+ stretch 1) run #f out)))))))))

  (define (%height-at distance heights first last d)
    (let search ([lo first] [hi last])
      (if (> (- hi lo) 1)
          (let ([mid (quotient (+ lo hi) 2)])
            (if (<= (flvector-ref distance mid) d) (search mid hi) (search lo mid)))
          (let ([a (flvector-ref heights lo)] [b (flvector-ref heights hi)]
                [span (- (flvector-ref distance hi) (flvector-ref distance lo))])
            (and (%known? a) (%known? b)
                 (if (> span 0)
                     (+ a (* (- b a) (max 0 (min 1 (/ (- d (flvector-ref distance lo)) span)))))
                     a))))))

  (define (route-profile sport results)
    "Returns the samples along the worked out stretches of RESULTS: an association list of vectors with an entry for each point, the distance along, longitude, latitude, height, slope, surface, way, grade, stretch and run."
    (let* ([points (%points results)]
           [n (vector-length points)]
           [field (lambda (i k) (vector-ref (vector-ref points i) k))]
           [distance (make-flvector n 0.0)]
           [heights (make-flvector n +nan.0)]
           [slopes (make-vector n #f)])
      (do ([i 0 (+ i 1)]) ((= i n))
        (flvector-set! heights i (field i 4))
        (when (> i 0)
          (flvector-set! distance i
            (fl+ (flvector-ref distance (- i 1))
                 (if (= (field i 0) (field (- i 1) 0))
                     (line-length (flvector (field (- i 1) 2) (field i 2)) (flvector (field (- i 1) 3) (field i 3)))
                     0.0)))))
      ;; The slope of a segment is over 100 m each side of its middle, within
      ;; its run.
      (let runs ([first 0])
        (when (< first n)
          (let ([last (let find ([i first]) (if (and (< (+ i 1) n) (= (field (+ i 1) 0) (field first 0))) (find (+ i 1)) i))])
            (do ([i (+ first 1) (+ i 1)]) ((> i last))
              (let* ([middle (/ (+ (flvector-ref distance (- i 1)) (flvector-ref distance i)) 2)]
                     [from (max (flvector-ref distance first) (- middle 100))]
                     [to (min (flvector-ref distance last) (+ middle 100))]
                     [a (and (> to from) (%height-at distance heights first last from))]
                     [b (and (> to from) (%height-at distance heights first last to))])
                (vector-set! slopes i (and a b (/ (- b a) (- to from))))))
            (runs (+ last 1)))))
      (let ([collect (lambda (proc) (list->vector (map proc (iota n))))])
        (list (cons 'distance (collect (lambda (i) (flvector-ref distance i))))
              (cons 'longitude (collect (lambda (i) (field i 2))))
              (cons 'latitude (collect (lambda (i) (field i 3))))
              (cons 'height (collect (lambda (i) (let ([h (field i 4)]) (and (%known? h) h)))))
              (cons 'slope slopes)
              (cons 'surface (collect (lambda (i) (%surface (field i 5)))))
              (cons 'way (collect (lambda (i) (%way (field i 5)))))
              (cons 'grade (collect (lambda (i) (%grade sport (field i 5)))))
              (cons 'tags (collect (lambda (i) (field i 5))))
              (cons 'stretch (collect (lambda (i) (field i 1))))
              (cons 'run (collect (lambda (i) (field i 0))))))))

  ;; Tobler's function on foot; by bike, the power that holds the flat speed
  ;; against air and rolling, at the mass and drag BRouter's profiles use.
  (define (%speed sport flat slope)
    ;; A bad height gives a slope of hundreds, which on foot takes for ever.
    (let ([slope (max -1.0 (min 1.0 slope))])
      (case sport
        [(hiking running hand)
         (/ (* flat (exp (* -3.5 (abs (+ slope 0.05))))) (exp (* -3.5 0.05)))]
        [else
         (let*-values ([(drag rolling) (case sport
                                         [(gravel) (values 0.3 0.005)]
                                         [(mtb) (values 0.3 0.015)]
                                         [else (values 0.225 0.01)])]
                       [(weight) (values (* 90 9.81))])
           (let ([power (+ (* drag flat flat flat) (* weight rolling flat))]
                 [most (max flat (/ 45.0 3.6))])
             (let halve ([lo 0.0] [hi most] [k 0])
               (if (= k 40)
                   lo
                   (let ([v (/ (+ lo hi) 2)])
                     (if (> (+ (* drag v v v) (* weight (+ rolling slope) v)) power)
                         (halve lo v (+ k 1))
                         (halve v hi (+ k 1))))))))])))

  (define (%column profile name) (cdr (assq name profile)))

  (define (%segments profile)
    (let ([run (%column profile 'run)])
      (filter (lambda (i) (= (vector-ref run i) (vector-ref run (- i 1))))
        (if (< (vector-length run) 2) '() (map (lambda (i) (+ i 1)) (iota (- (vector-length run) 1)))))))

  (define (%length profile i)
    (let ([distance (%column profile 'distance)])
      (- (vector-ref distance i) (vector-ref distance (- i 1)))))

  (define (%lengths profile segments groups of)
    (let ([sums (make-hashtable string-hash string=?)])
      (for-each (lambda (i) (hashtable-update! sums (of i) (lambda (sum) (+ sum (%length profile i))) 0.0)) segments)
      (filter values
        (map (lambda (group) (let ([sum (hashtable-ref sums group #f)]) (and sum (cons group sum)))) groups))))

  (define (%warnings profile segments sport preferences)
    (let* ([tags (%column profile 'tags)]
           [way (%column profile 'way)]
           [surface (%column profile 'surface)]
           [grade (%column profile 'grade)]
           [distance (%column profile 'distance)]
           [bike? (memq sport '(cycling road gravel mtb))]
           [warn (lambda (kind text least test)
                   (let loop ([segments segments] [from #f] [to #f] [out '()])
                     (define (ended)
                       (if (and from (>= (- (vector-ref distance to) (vector-ref distance (- from 1))) least))
                           (cons (list (cons 'kind kind) (cons 'text text)
                                       (cons 'at (vector-ref distance (- from 1)))
                                       (cons 'length (- (vector-ref distance to) (vector-ref distance (- from 1)))))
                             out)
                           out))
                     (cond
                       [(null? segments) (reverse (ended))]
                       [(test (car segments))
                        (let ([i (car segments)])
                          (if (and from (= i (+ to 1)))
                              (loop (cdr segments) from i out)
                              (loop (cdr segments) i i (ended))))]
                       [else (loop (cdr segments) #f #f (ended))])))])
      (list-sort
        (lambda (a b) (< (cdr (assq 'at a)) (cdr (assq 'at b))))
        (append
          (warn 'ferry "Ferry" 0 (lambda (i) (equal? (vector-ref way i) "Ferry")))
          (warn 'steps "Steps" 0 (lambda (i) (equal? (vector-ref way i) "Steps")))
          (warn 'construction "Under construction" 0 (lambda (i) (equal? (%tag (vector-ref tags i) "highway") "construction")))
          (if bike?
              (append
                (warn 'sand "Sand" 20 (lambda (i) (equal? (%tag (vector-ref tags i) "surface") "sand")))
                (warn 'no-bicycles "Cycling not allowed" 20
                  (lambda (i) (member (%tag (vector-ref tags i) "bicycle") '("no" "dismount")))))
              '())
          (if (eq? sport 'road)
              (warn 'surface "Unpaved for a road bike" 100
                (lambda (i) (member (vector-ref surface i) '("Gravel" "Unpaved" "Earth or sand" "Rock"))))
              '())
          (if (memq sport '(hiking running))
              (warn 'grade (format "Trail harder than T~a" (cdr (assq 'trail preferences))) 0
                (lambda (i)
                  (let ([g (vector-ref grade i)])
                    (and (not (equal? g "Not graded"))
                         (> (- (char->integer (string-ref g 1)) 48) (cdr (assq 'trail preferences)))))))
              '())))))

  ;; Climb and descent are those activities would give a ride of the route
  ;; at these times, so that a plan and its ride compare: it averages noisy
  ;; heights before counting them.
  (define (%ridden profile times)
    (let ([n (vector-length (%column profile 'distance))])
      (if (< n 2)
          '()
          (derived-figures
            (car (derive-recordings
                   (list (list (cons 'sport 'other) (cons 'start 0) (cons 'timed #t)
                               (cons 'series
                                 (list (cons 'time times)
                                       (cons 'latitude (%column profile 'latitude))
                                       (cons 'longitude (%column profile 'longitude))
                                       (cons 'stretch (%column profile 'run))
                                       (cons 'altitude (%column profile 'height))))))))))))

  (define (route-figures sport preferences speed results)
    "Returns the figures of the worked out stretches of RESULTS, at SPEED km/h on the flat: an association list in metres and seconds, climb and descent by the rule of activities."
    (let* ([profile (route-profile sport results)]
           [segments (%segments profile)]
           [slope (%column profile 'slope)]
           [flat (/ speed 3.6)]
           [times (let ([times (make-vector (vector-length slope) 0.0)])
                    (do ([i 1 (+ i 1)]) ((>= i (vector-length times)) times)
                      (vector-set! times i
                        (+ (vector-ref times (- i 1))
                           (/ (- (vector-ref (%column profile 'distance) i) (vector-ref (%column profile 'distance) (- i 1)))
                              (%speed sport flat (or (vector-ref slope i) 0.0)))))))]
           [ridden (%ridden profile times)]
           [ridden (lambda (name) (cond [(assq name ridden) => cdr] [else #f]))])
      (list
        (cons 'distance (fold-left (lambda (sum i) (+ sum (%length profile i))) 0.0 segments))
        (cons 'climb (ridden 'climb))
        (cons 'descent (ridden 'descent))
        (cons 'highest (ridden 'highest))
        (cons 'lowest (ridden 'lowest))
        (cons 'time (if (null? segments) 0.0 (vector-ref times (- (vector-length times) 1))))
        (cons 'slope (%lengths profile segments slope-bands (lambda (i) (slope-band (vector-ref slope i)))))
        (cons 'surface (%lengths profile segments surface-groups (lambda (i) (vector-ref (%column profile 'surface) i))))
        (cons 'way (%lengths profile segments way-groups (lambda (i) (vector-ref (%column profile 'way) i))))
        (cons 'grade (%lengths profile segments
                       (append (map car (if (eq? sport 'mtb) mtb-grades foot-grades)) '("Not graded"))
                       (lambda (i) (vector-ref (%column profile 'grade) i))))
        (cons 'warnings (%warnings profile segments sport preferences))))))
