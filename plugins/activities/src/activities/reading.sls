#!tuna
(plugin (activities reading))
(import (activities store) (activities text) (activities graphs) (ui graph) (only (activities figures) derive-recordings derived-figures derived-laps) (tables) (json))

(define-record-type graph
  (sealed #t)
  (fields series name unit rest most size levels paths))

;; Places along are shares of the whole, for each axis.
(define-record-type lap
  (sealed #t)
  (fields figures from to by-distance by-time judged))

(define-record-type reading
  (sealed #t)
  (fields count drawn step series positions size climb-computed?
          graphs laps split? judged-by-power? pauses lost ticks data track marks))

(define %most-samples 2000)

(define %least-positions 20)

(define %lost-seconds 20)

(define (figure-in figures name) (cond [(assq name figures) => cdr] [else #f]))

(define (positive v) (and v (> v 0) v))

;; A sport told in speed is judged by power where there is any: a rider's
;; speed is the hill's and the wind's too.
(define (by-power? sport power) (and power (not (activities/text:pace? sport))))

(define (%graph-order sport power?)
  (cond
    [(eq? sport 'hiking) '(altitude heart-rate speed)]
    [power? '(power heart-rate speed altitude)]
    [else '(speed heart-rate altitude power)]))

(define (%place-in order name) (let loop ([order order] [i 0]) (cond [(null? order) i] [(eq? (car order) name) i] [else (loop (cdr order) (+ i 1))])))

(define (%round-text v) (let ([tenths (exact (round (* 10 v)))]) (if (= 0 (mod tenths 10)) (number->string (div tenths 10)) (format "~,1f" (/ tenths 10.0)))))

(define (%series-name name)
  (let ([kind (tables:ref activities/store:series-kinds name)])
    (or (and kind (activities/store:series-kind-label kind)) (symbol->string name))))

(define (%unit-text name)
  (let* ([kind (tables:ref activities/store:series-kinds name)] [unit (and kind (activities/store:series-kind-unit kind))])
    (case unit
      [(#f) ""] [(celsius) "°C"] [(metre) "m"] [(second) "s"] [(watt) "W"] [(beat-per-minute) "bpm"] [(turn-per-minute) "/min"]
      [(metre-per-second) "m/s"] [(degree) "°"] [(one) ""] [else (symbol->string unit)])))

(define-record-type %look
  (sealed #t)
  (fields name unit text per rest most size low-share high-share least from-zero?))

;; RAW is the values before a page's samples were made of them, which alone
;; hold the highest.
(define (%look-of name a values raw)
  (let ([sport (activities/store:activity-sport a)] [figure (lambda (name) (activities/store:figure a name))])
    (case name
      [(speed)
       (let ([fast (quantile (vector-sort < (list->vector values)) 0.995)])
         (make-%look (activities/text:rate-name sport) (activities/text:rate-unit sport) (lambda (v) (activities/text:rate-text sport v))
           (/ 3600 (activities/text:length-metres)) (or (figure 'average-speed) (mean values))
           (string-append "fastest " (activities/text:rate-text sport fast)) 1.15 0.04 0.995 (* 0.25 fast) #f))]
      [(power)
       (make-%look "Power" "W" activities/text:count 1 (or (figure 'average-power) (mean values))
         (string-append "highest " (activities/text:count (largest raw))) (if (activities/text:pace? sport) 0.85 1.3) 0 0.995 20.0 #t)]
      [(heart-rate)
       (make-%look "Heart rate" "bpm" activities/text:count 1 (or (figure 'average-heart-rate) (mean values))
         (string-append "highest " (activities/text:count (largest raw))) 1 0.004 0.995 20.0 #f)]
      [(altitude)
       (make-%look "Elevation" (activities/text:height-unit) activities/text:height-text (/ 1 (activities/text:height-metres))
         (or (figure 'highest) (largest values))
         (string-append "lowest " (activities/text:height-text (or (figure 'lowest) (fold-left min (car values) values))))
         (if (eq? sport 'hiking) 1.6 1) 0 1 30.0 #f)]
      [(cadence)
       (make-%look (activities/text:cadence-name sport) (activities/text:cadence-unit sport) (lambda (v) (activities/text:cadence-text sport v))
         (if (activities/text:steps? sport) 2 1) (or (figure 'average-cadence) (mean values)) #f 0.7 0.04 0.995
         (if (activities/text:steps? sport) 10.0 20.0) #f)]
      [else (make-%look (%series-name name) (%unit-text name) %round-text 1 (mean values) #f 0.7 0 1 5.0 #f)])))

(define (%level-text look sport name v)
  (if (and (eq? name 'speed) (activities/text:pace? sport))
      (activities/text:pace (/ (activities/text:pace-metres sport) v))
      (%round-text (* v (%look-per look)))))

;; Zero of these is a stop, or a sensor that lost touch.
(define (%told name values) (if (memq name '(speed power heart-rate cadence)) (filter (lambda (v) (> v 0)) values) values))

(define (%shown? name values count)
  (and (pair? values)
       (if (eq? name 'altitude)
           (> (- (largest values) (fold-left min (car values) values)) 0)
           (> (length (%told name values)) (* 0.1 count)))))

(define (%share-below v low high) (- 1.0 (max 0.0 (min 1.0 (/ (- v low) (- high low))))))

;; A pace from one moment to the next is mostly the device's error, so a
;; graph shows it over some seconds more than the stored speed is.
(define (%steadied a samples name)
  (let* ([values (cdr (assq name (thinned-values samples)))] [sport (activities/store:activity-sport a)]
         [seconds (case name
                    [(speed) (cond [(memq sport '(hiking walking)) 25.0] [(activities/text:pace? sport) 15.0] [else 5.0])]
                    [(cadence) 8.0]
                    [(power) 3.0]
                    [else #f])])
    (if seconds (smoothed values samples seconds) values)))

(define (%graph-of a samples series name)
  (let* ([column (%steadied a samples name)] [values (known-values column)] [sport (activities/store:activity-sport a)]
         [look (%look-of name a values (known-values (cdr (assq name series))))] [text (%look-text look)])
    (let-values ([(low high)
                  (value-range (%told name values)
                    (%look-low-share look) (%look-high-share look) (%look-least look) (%look-from-zero? look))])
      (let ([paths-along (lambda (along stretch) (let-values ([(line area) (ui/graph:paths along column low high stretch)]) (cons line area)))])
        (cons
          (make-graph name (%look-name look) (%look-unit look) (text (%look-rest look)) (%look-most look) (%look-size look)
            (map (lambda (v) (cons (%share-below v low high) (%level-text look sport name v)))
              (if (and (eq? name 'speed) (activities/text:pace? sport))
                  (ui/graph:pace-levels low high (activities/text:pace-metres sport))
                  (ui/graph:levels low high (%look-per look))))
            (list (cons 'time (paths-along (thinned-time samples) (thinned-stretch samples)))
                  (cons 'distance (and (thinned-distance samples) (paths-along (thinned-distance samples) #f)))))
          (cons (symbol->string name)
            (list (cons "text" (vector-of (lambda (v) (if (known? v) (text v) "–")) column))
                  (cons "down"
                    (vector-of (lambda (v) (if (known? v) (exact (round (* 1000 (%share-below v low high)))) 'null)) column)))))))))

(define (%graphs a samples series)
  (let* ([values (thinned-values samples)] [sport (activities/store:activity-sport a)]
         [shown (filter (lambda (s)
                          (let ([kind (tables:ref activities/store:series-kinds (car s))])
                            (and (or (not kind) (activities/store:series-kind-label kind))
                                 (%shown? (car s) (known-values (cdr s)) (thinned-count samples)))))
                        values)]
         [names (map car shown)] [order (%graph-order sport (by-power? sport (memq 'power names)))]
         [names (list-sort (lambda (x y) (< (%place-in order x) (%place-in order y))) names)])
    (map (lambda (name) (%graph-of a samples series name)) names)))

(define (%recording a series laps)
  `((sport . ,(activities/store:activity-sport a)) (start . 0)
    (series ,@(map (lambda (s) (cons (car s) (vector-of values (cdr s)))) series))
    (laps ,@laps)))

(define %least-to-split 3000)

(define (%split-metres a) (if (activities/text:in-metres? (activities/store:activity-sport a)) 1000.0 (activities/text:length-metres)))

;; The first and the last sample's times are not among the thinned ones.
(define (%splits samples start end metres)
  (let ([whole (distance-at samples end)])
    (if (<= whole %least-to-split)
        '()
        (let loop ([k 1] [from start] [out '()])
          (let ([to (if (< (* k metres) whole) (time-at samples (* k metres)) end)])
            (if (>= to end)
                (reverse (if (> (- end from) 5) (cons (%lap-span from end) out) out))
                (loop (+ k 1) to (cons (%lap-span from to) out))))))))

(define (%lap-span from to) (list (cons 'start from) (cons 'elapsed-time (- to from))))

(define (%laps samples laps by-power?)
  (let* ([time (and samples (thinned-time samples))] [last (and time (- (thinned-count samples) 1))]
         [ends (lambda (lap) (let ([start (figure-in lap 'start)]) (values start (+ start (or (figure-in lap 'elapsed-time) 0)))))]
         [end (if time (flvector-ref time last) (fold-left (lambda (end lap) (let-values ([(from to) (ends lap)]) (max end to))) 0 laps))]
         [whole (and time (thinned-distance samples) (distance-at samples end))]
         [share (lambda (from to whole) (and whole (> whole 0) (cons (max 0 (min 1 (/ from whole))) (max 0 (min 1 (/ to whole))))))]
         [judged (lambda (lap) (or (if by-power? (figure-in lap 'average-power) (figure-in lap 'average-speed)) 0))])
    (map (lambda (lap)
           (let-values ([(from to) (ends lap)])
             (make-lap lap from to
               (and whole (share (distance-at samples from) (distance-at samples to) whole)) (share from to end) (judged lap))))
      laps)))

(define (%share-text v) (exact (round (* 10000 v))))

(define (%shares v)
  (let ([last (flvector-ref v (- (flvector-length v) 1))])
    (vector-of (lambda (x) (if (> last 0) (%share-text (/ x last)) 0)) v)))

(define (%along-text sport metres)
  (if (activities/text:in-metres? sport)
      (string-append (activities/text:count metres) " m")
      (string-append (activities/text:length-text metres) " " (activities/text:length-unit))))

(define (%rounded-degree d) (/ (round (* d 1e6)) 1e6))

(define (%position samples i)
  (let ([longitude (flvector-ref (thinned-longitude samples) i)] [latitude (flvector-ref (thinned-latitude samples) i)])
    (and (known? latitude) (cons (%rounded-degree longitude) (%rounded-degree latitude)))))

(define (%index-at time t)
  (let ([last (- (flvector-length time) 1)])
    (let loop ([i 0]) (if (or (= i last) (>= (flvector-ref time i) t)) i (loop (+ i 1))))))

(define (%data a samples mapped? series laps)
  (let ([sport (activities/store:activity-sport a)] [time (thinned-time samples)] [distance (thinned-distance samples)] [n (thinned-count samples)])
    (json->bytevector
      (list (cons "time" (%shares time))
            (cons "distance" (if distance (%shares distance) 'null))
            (cons "place"
              (vector-map
                (lambda (i)
                  (let ([clock (activities/text:clock (flvector-ref time i))])
                    (if distance (string-append (%along-text sport (flvector-ref distance i)) "   " clock) clock)))
                (list->vector (iota n))))
            (cons "points"
              (if mapped?
                  (vector-map (lambda (i) (let ([p (%position samples i)]) (if p (vector (car p) (cdr p)) 'null))) (list->vector (iota n)))
                  'null))
            (cons "laps"
              (list->vector (map (lambda (lap) (vector (%index-at time (lap-from lap)) (%index-at time (lap-to lap)))) laps)))
            (cons "series" series)))))

(define %far-metres 50)

(define (%apart p q)
  (let ([along (* (- (car q) (car p)) (cos (/ (* (cdr p) 3.141592653589793) 180)))] [up (- (cdr q) (cdr p))])
    (* 111195 (sqrt (+ (* along along) (* up up))))))

;; The track is broken where the recording was, and where the position was
;; lost for long and found again far off: a straight line there would be
;; drawn as a way taken.
(define (%track samples)
  (let ([stretch (thinned-stretch samples)] [time (thinned-time samples)])
    (let loop ([i 0] [last #f] [run '()] [out '()])
      (cond
        [(= i (thinned-count samples)) (reverse (if (null? run) out (cons (reverse run) out)))]
        [(%position samples i) =>
         (lambda (p)
           (if (and last (= (flvector-ref stretch i) (flvector-ref stretch last))
                    (or (< (- (flvector-ref time i) (flvector-ref time last)) %lost-seconds) (< (%apart (car run) p) %far-metres)))
               (loop (+ i 1) i (cons p run) out)
               (loop (+ i 1) i (list p) (if (null? run) out (cons (reverse run) out)))))]
        [else (loop (+ i 1) last run out)]))))

(define %most-marks 16)

(define (%marks a samples)
  (let ([distance (thinned-distance samples)])
    (if distance
        (let* ([n (thinned-count samples)] [metres (%split-metres a)] [whole (/ (flvector-ref distance (- n 1)) metres)]
               [every (or (find (lambda (k) (<= (/ whole k) %most-marks)) '(1 2 5 10 20)) 50)])
          (let loop ([k every] [i 0] [out '()])
            (cond
              [(or (= i n) (>= k (- whole 0.15))) (reverse out)]
              [(>= (flvector-ref distance i) (* k metres))
               (let ([p (%position samples i)])
                 (if p (loop (+ k every) i (cons (list (car p) (cdr p) (number->string k)) out)) (loop k (+ i 1) out)))]
              [else (loop k (+ i 1) out)])))
        '())))

(define %time-steps '(60 120 300 600 900 1200 1800 3600 5400 7200 10800 14400))

(define %distance-steps '(1/4 1/2 1 2 5 10 20 50 500 1000 2000 5000))

;; A wide view has room for nine marks along an axis and a narrow one for
;; five, and one screen is drawn for both.
(define (%ticks-along span steps text most)
  (map (lambda (most) (map (lambda (tick) (cons (car tick) (text (cdr tick)))) (ui/graph:ticks span steps most))) most))

(define %most-ticks '(9 5))

;; Times with hours in them take more room.
(define (%most-time-ticks time) (cond [(< time 3600) %most-ticks] [(< time 36000) '(6 3)] [else '(5 3)]))

(define (%tick-text v)
  (cond [(integer? v) (activities/text:count v)] [(integer? (* 10 v)) (%round-text v)] [else (format "~,2f" (inexact v))]))

(define (%ticks a samples)
  (let* ([last (- (thinned-count samples) 1)] [distance (thinned-distance samples)] [sport (activities/store:activity-sport a)]
         [metres (if (activities/text:in-metres? sport) 1.0 (activities/text:length-metres))]
         [time (flvector-ref (thinned-time samples) last)] [whole (and distance (/ (flvector-ref distance last) metres))])
    (list (cons 'time (if (> time 0) (%ticks-along time %time-steps activities/text:clock (%most-time-ticks time)) '(() ())))
          (cons 'distance
            (if (and whole (> whole 0))
                (%ticks-along whole %distance-steps %tick-text %most-ticks)
                '(() ()))))))

(define (%count-known v) (let loop ([i 0] [n 0]) (if (= i (flvector-length v)) n (loop (+ i 1) (if (known? (flvector-ref v i)) (+ n 1) n)))))

(define (%middle-step time)
  (let ([n (flvector-length time)])
    (if (< n 2) #f (quantile (vector-sort < (list->vector (map (lambda (i) (- (flvector-ref time (+ i 1)) (flvector-ref time i))) (iota (- n 1))))) 1/2))))

(define (%size path) (if (file-exists? path) (call-with-port (open-file-input-port path) file-length) #f))

(define (%share-of-whole samples v) (let ([last (flvector-ref v (- (thinned-count samples) 1))]) (lambda (x) (if (> last 0) (/ x last) 0))))

(define (%spans-along samples spans)
  (let ([along (lambda (v)
                 (and v (let ([share (%share-of-whole samples v)])
                          (map (lambda (s) (cons (share (flvector-ref v (car s))) (share (flvector-ref v (cdr s))))) spans))))])
    (list (cons 'time (along (thinned-time samples))) (cons 'distance (along (thinned-distance samples))))))

(define (%pauses-along samples)
  (let ([by-time (%share-of-whole samples (thinned-time samples))]
        [by-distance (and (thinned-distance samples) (%share-of-whole samples (thinned-distance samples)))])
    (map (lambda (p)
           (list (- (pause-end p) (pause-start p)) (by-time (pause-start p)) (by-time (pause-end p)) (and by-distance (by-distance (pause-distance p)))))
      (pauses samples))))

;; The stored climb is this very number when the rules worked it out, since
;; they do so from the same samples again.
(define (work-out a series laps)
  "Returns what the page of activity A is drawn from, worked out from its SERIES and LAPS, on any thread."
  (let* ([size (%size (activities/store:activity-path a))] [sport (activities/store:activity-sport a)])
    (if (null? series)
        (make-reading 0 0 #f '() 0 size #f '() (if (or (null? laps) (null? (cdr laps))) '() (%laps #f laps #f)) #f #f '() #f #f #f '() '())
        (let* ([samples (thin series %most-samples)] [time (cdr (assq 'time series))] [count (flvector-length time)]
               [known (if (thinned-latitude samples) (%count-known (cdr (assq 'latitude series))) 0)] [mapped? (> known %least-positions)]
               [split? (and (null? (if (pair? laps) (cdr laps) '())) (thinned-distance samples) #t)]
               [derived (car (derive-recordings (list (%recording a series (if split? (%splits samples (flvector-ref time 0) (flvector-ref time (- count 1)) (%split-metres a)) '())))))]
               [split? (and split? (pair? (derived-laps derived)))] [laps (cond [split? (derived-laps derived)] [(and (pair? laps) (pair? (cdr laps))) laps] [else '()])]
               [by-power? (and (by-power? sport (exists (lambda (lap) (positive (figure-in lap 'average-power))) laps)) #t)]
               [laps (%laps samples laps by-power?)] [graphs (%graphs a samples series)])
          (make-reading count (thinned-count samples) (%middle-step time) (map car series) (/ known count) size
            (eqv? (activities/store:figure a 'climb) (figure-in (derived-figures derived) 'climb))
            (map car graphs) laps split? by-power? (%pauses-along samples)
            (%spans-along samples (if mapped? (lost-spans samples %lost-seconds) '()))
            (%ticks a samples) (%data a samples mapped? (map cdr graphs) laps)
            (if mapped? (%track samples) '()) (if mapped? (%marks a samples) '()))))))
