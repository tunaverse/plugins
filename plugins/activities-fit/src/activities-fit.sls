#!tuna
(plugin activities-fit)
(import (fit) (tables) (activities store))

(define (%real m key)
  (let ([v (fit-ref m key)])
    (and (real? v) v)))

(define (%string m key)
  (let ([v (fit-ref m key)])
    (and (string? v) v)))

(define (%known . pairs)
  (filter cdr pairs))

(define (%sum a b) (and a (+ a (or b 0))))

(define (%sport sport sub-sport)
  (case sport
    [(running)
     (case sub-sport [(trail) 'trail-running] [(track) 'track-running] [(treadmill) 'treadmill-running] [else 'running])]
    [(cycling)
     (case sub-sport
       [(mountain) 'mountain-biking]
       [(gravel-cycling cyclocross) 'gravel-cycling]
       [(indoor-cycling spin) 'indoor-cycling]
       [(virtual-activity) 'virtual-cycling]
       [else 'cycling])]
    [(walking) 'walking]
    [(hiking) 'hiking]
    [(swimming) (if (eq? sub-sport 'lap-swimming) 'pool-swimming 'open-water-swimming)]
    [(rowing) (if (eq? sub-sport 'indoor-rowing) 'indoor-rowing 'rowing)]
    [(fitness-equipment) (if (eq? sub-sport 'indoor-rowing) 'indoor-rowing 'other)]
    [(training) (case sub-sport [(strength-training) 'strength] [(yoga) 'yoga] [else 'other])]
    [else 'other]))

(define (%figures m)
  (%known
    (cons 'elapsed-time (%real m 'total-elapsed-time))
    (cons 'timer-time (%real m 'total-timer-time))
    (cons 'distance (%real m 'total-distance))
    (cons 'climb (%real m 'total-ascent))
    (cons 'descent (%real m 'total-descent))
    (cons 'average-heart-rate (%real m 'avg-heart-rate))
    (cons 'average-cadence (%sum (%real m 'avg-cadence) (%real m 'avg-fractional-cadence)))
    (cons 'average-power (%real m 'avg-power))
    (cons 'energy (let ([calories (%real m 'total-calories)]) (and calories (* calories 4184))))))

(define (%starts-with? text start)
  (let ([n (string-length start)]) (and (fx>= (string-length text) n) (string=? start (substring text 0 n)))))

(define (%capitalized text)
  (string-append (string-upcase (substring text 0 1)) (substring text 1 (string-length text))))

;; An app with no number of its own says development. Apple's do, and put
;; the model, such as Watch7,4, where others have a name.
(define (%device m)
  (let ([maker (fit-ref m 'manufacturer)] [product (%string m 'product-name)])
    (cond
      [(and product (eq? maker 'development) (or (%starts-with? product "Watch") (%starts-with? product "iPhone")))
       (string-append "Apple " product)]
      [product]
      [(and (symbol? maker) (not (eq? maker 'development))) (%capitalized (symbol->string maker))]
      [else #f])))

(define (%collect bytes)
  (let ([sessions '()] [records '()] [laps '()] [restarts '()] [stopped? #f] [timed? #f] [offset #f] [device #f])
    (fit-fold
      (lambda (none m)
        (case (fit-message-name m)
          [(session) (set! sessions (cons m sessions))]
          [(record) (set! records (cons m records))]
          [(lap) (set! laps (cons m laps))]
          [(event)
           (when (eq? (fit-ref m 'event) 'timer)
             (set! timed? #t)
             (case (fit-ref m 'event-type)
               [(stop stop-all) (set! stopped? #t)]
               [(start)
                (when (and stopped? (%real m 'timestamp))
                  (set! restarts (cons (%real m 'timestamp) restarts)))
                (set! stopped? #f)]))]
          [(activity)
           (let ([utc (%real m 'timestamp)] [local (%real m 'local-timestamp)])
             (when (and utc local) (set! offset (- local utc))))]
          [(file-id)
           (set! device (%device m))])
        none)
      #f bytes)
    (values (reverse! sessions) (reverse! records) (reverse! laps) (list-sort < restarts) timed? offset device)))

;; Only an offset in whole quarters of an hour within 14 hours, and not 0,
;; is taken for a zone: devices that do not know theirs write others.
(define (%zone offset)
  (and offset (not (= offset 0)) (= 0 (mod offset 900)) (<= (abs offset) (* 14 3600))
       (let ([minutes (div (abs offset) 60)]
             [two (lambda (n) (if (< n 10) (format "0~a" n) (number->string n)))])
         (format "~a~a:~a" (if (< offset 0) "-" "+") (two (div minutes 60)) (two (mod minutes 60))))))

(define (%record-time m) (%real m 'timestamp))

(define (%session-start session records)
  (or (%real session 'start-time)
      (let ([first (find %record-time records)]) (and first (%record-time first)))
      (let ([end (%real session 'timestamp)] [elapsed (%real session 'total-elapsed-time)])
        (and end elapsed (- end elapsed)))))

;; A record from before every session's start goes to the earliest, so
;; none is lost.
(define (%owner starts time)
  (let ([sorted (list-sort (lambda (a b) (< (cdr a) (cdr b))) starts)])
    (let loop ([rest (cdr sorted)] [best (car (car sorted))])
      (if (and (pair? rest) time (<= (cdr (car rest)) time))
          (loop (cdr rest) (car (car rest)))
          best))))

(define (%samples records start base restarts)
  (let ([vector-of (lambda (read) (list->vector (map read records)))]
        [position (lambda (key) (lambda (m) (let ([v (%real m key)]) (and v (fit-semicircles->degrees v)))))]
        [either (lambda (key else-key) (lambda (m) (or (%real m key) (%real m else-key))))])
    (list
      (cons 'time (vector-of (lambda (m) (let ([t (%record-time m)]) (and t (- t start))))))
      (cons 'latitude (vector-of (position 'position-lat)))
      (cons 'longitude (vector-of (position 'position-long)))
      (cons 'altitude (vector-of (either 'enhanced-altitude 'altitude)))
      (cons 'distance (vector-of (lambda (m) (let ([d (%real m 'distance)]) (and d (- d base))))))
      (cons 'speed (vector-of (either 'enhanced-speed 'speed)))
      (cons 'heart-rate (vector-of (lambda (m) (%real m 'heart-rate))))
      (cons 'cadence (vector-of (lambda (m) (%sum (%real m 'cadence) (%real m 'fractional-cadence)))))
      (cons 'power (vector-of (lambda (m) (%real m 'power))))
      (cons 'temperature (vector-of (lambda (m) (%real m 'temperature))))
      (cons 'stretch (vector-of (lambda (m)
                                  (let ([t (%record-time m)])
                                    (length (filter (lambda (r) (and t (<= r t))) restarts)))))))))

(define (%lap m start)
  (let ([at (or (%real m 'start-time)
                (let ([end (%real m 'timestamp)] [elapsed (%real m 'total-elapsed-time)])
                  (and end elapsed (- end elapsed))))])
    (and at (cons (cons 'start (- at start)) (%figures m)))))

(define (%recording sport start place zone device figures records laps base restarts timed?)
  (append
    `((sport . ,sport) (start . ,start) (place . ,place) (figures . ,figures))
    (if timed? '((timed . #t)) '())
    (if zone `((zone . ,zone)) '())
    (if device `((device . ,device)) '())
    (if (null? records) '() `((series . ,(%samples records start base restarts))))
    (if (null? laps) '() `((laps . ,(filter values (map (lambda (m) (%lap m start)) laps)))))))

(define (%no-times) (error 'activities-fit activities/store:no-times))

(define (%without-sessions records laps restarts timed? zone device)
  (let ([first (find %record-time records)])
    (unless first (%no-times))
    (list (%recording 'other (%record-time first) 1 zone device '() records laps 0 restarts timed?))))

;; A file's distance counts from its start, so each session's series starts
;; where the session does.
(define (%read bytes)
  (let-values ([(sessions records laps restarts timed? offset device) (%collect bytes)])
    (let ([zone (%zone offset)])
      (if (null? sessions)
          (%without-sessions records laps restarts timed? zone device)
          (let* ([starts (map (lambda (session place)
                                (let ([start (%session-start session records)])
                                  (unless start (%no-times))
                                  (cons place start)))
                           sessions (cdr (iota (+ (length sessions) 1))))]
                 [mine (lambda (messages place time-of)
                         (filter (lambda (m) (= (%owner starts (time-of m)) place)) messages))])
            (filter values
              (map (lambda (session p)
                     (and (not (eq? (fit-ref session 'sport) 'transition))
                          (let ([records (mine records (car p) %record-time)])
                            (%recording (%sport (fit-ref session 'sport) (fit-ref session 'sub-sport))
                              (cdr p) (car p) zone device (%figures session) records
                              (mine laps (car p) (lambda (m) (%real m 'start-time)))
                              (cond [(exists (lambda (m) (%real m 'distance)) records)] [else 0])
                              restarts timed?))))
                sessions starts)))))))

(tables:set! activities/store:formats "fit" (activities/store:file-format %read 2))
