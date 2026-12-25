#!tuna
(plugin activities-tcx)
(import (xml read) (only (datetime) iso8601->instant instant-seconds instant-nanosecond) (tables) (activities store))

(define (%children element name)
  (filter (lambda (c) (and (xml-element? c) (string=? (xml-tag-name c) name))) (xml-element-children element)))

(define (%child element name)
  (let ([found (%children element name)])
    (and (pair? found) (car found))))

(define (%path element . names)
  (fold-left (lambda (element name) (and element (%child element name))) element names))

(define (%text element)
  (and element (apply string-append (filter string? (xml-element-children element)))))

(define (%trimmed text)
  (let loop ([from 0] [to (string-length text)])
    (cond
      [(and (< from to) (char-whitespace? (string-ref text from))) (loop (+ from 1) to)]
      [(and (< from to) (char-whitespace? (string-ref text (- to 1)))) (loop from (- to 1))]
      [else (substring text from to)])))

;; string->number also reads Scheme's own notations, such as #x1F, and
;; exact integers of any length.
(define (%number text)
  (and text
       (let ([text (%trimmed text)])
         (and (< (string-length text) 40)
              (for-all (lambda (c) (or (char<=? #\0 c #\9) (memv c '(#\+ #\- #\. #\e #\E)))) (string->list text))
              (let ([v (string->number text 10)])
                (and v (real? v) v))))))

(define (%time text)
  (and text
       (let ([instant (iso8601->instant (%trimmed text))])
         (and instant (+ (instant-seconds instant) (/ (instant-nanosecond instant) 1000000000))))))

(define (%number-at element . names)
  (%number (%text (apply %path element names))))

(define (%extension element group name)
  (let ([extensions (%child element "Extensions")])
    (and extensions
         ;; Garmin's export writes a group for each value.
         (exists (lambda (g) (%number-at g name)) (%children extensions group)))))

(define (%point point stretch)
  (let ([moment (%time (%text (%child point "Time")))])
    (and moment
         (list moment
               (%number-at point "Position" "LatitudeDegrees")
               (%number-at point "Position" "LongitudeDegrees")
               (%number-at point "AltitudeMeters")
               (%number-at point "DistanceMeters")
               (%number-at point "HeartRateBpm" "Value")
               (or (%number-at point "Cadence") (%extension point "TPX" "RunCadence"))
               (%extension point "TPX" "Speed")
               (%extension point "TPX" "Watts")
               stretch))))

(define %series '(time latitude longitude altitude distance heart-rate cadence speed power stretch))

;; A second Track in a lap says recording stopped in it; a new Lap alone
;; does not.
(define (%points laps)
  (let loop ([laps laps] [stretch 0] [points '()])
    (if (null? laps)
        (reverse points)
        (let tracks ([rest (%children (car laps) "Track")] [first? #t] [stretch stretch] [points points])
          (if (null? rest)
              (loop (cdr laps) stretch points)
              (let ([stretch (if first? stretch (+ stretch 1))])
                (tracks (cdr rest) #f stretch
                  (fold-left (lambda (points p)
                               (let ([point (%point p stretch)])
                                 (if point (cons point points) points)))
                    points (%children (car rest) "Trackpoint")))))))))

(define (%known . pairs) (filter cdr pairs))

(define (%lap-start lap) (%time (xml-attribute-ref lap "StartTime")))

(define (%lap-figures lap)
  (%known
    (cons 'timer-time (%number-at lap "TotalTimeSeconds"))
    (cons 'distance (%number-at lap "DistanceMeters"))
    (cons 'energy (let ([calories (%number-at lap "Calories")]) (and calories (* calories 4184))))
    (cons 'average-heart-rate (%number-at lap "AverageHeartRateBpm" "Value"))
    (cons 'average-cadence (or (%number-at lap "Cadence") (%extension lap "LX" "AvgRunCadence")))
    (cons 'average-power (%extension lap "LX" "AvgWatts"))))

;; A sum over laps of which one lacks the figure would fall short.
(define (%total laps name)
  (let ([values (map (lambda (lap) (cond [(assq name lap) => cdr] [else #f])) laps)])
    (and (pair? values) (for-all (lambda (v) v) values) (cons name (apply + values)))))

(define (%recording activity place)
  (let* ([laps (%children activity "Lap")]
         [figures (map %lap-figures laps)]
         [points (%points laps)]
         [starts (map %lap-start laps)]
         ;; The first lap may start either side of the first point, and the
         ;; earlier leaves neither before the start.
         [first (filter values (list (and (pair? starts) (car starts)) (and (pair? points) (car (car points)))))]
         [start (if (pair? first) (apply min first) (%time (%text (%child activity "Id"))))])
    (unless start (error 'activities-tcx activities/store:no-times))
    (let* ([sport (xml-attribute-ref activity "Sport")]
           [device (%text (%path activity "Creator" "Name"))]
           [totals (filter values (map (lambda (name) (%total figures name)) '(timer-time distance energy)))]
           ;; With no trackpoints the laps say how long it went on.
           [elapsed (and (null? points)
                         (pair? laps)
                         (let ([end (car (last-pair starts))] [last (%number-at (car (last-pair laps)) "TotalTimeSeconds")])
                           (and end last (- (+ end last) start))))])
      (append
        `((sport . ,(if sport (activities/store:word-sport sport) 'other))
          (start . ,start)
          (place . ,place)
          (figures . ,(if elapsed (cons (cons 'elapsed-time elapsed) totals) totals))
          (laps . ,(filter values
                     (map (lambda (at lap) (and at (cons (cons 'start (- at start)) lap))) starts figures))))
        (if (and device (not (string=? (%trimmed device) ""))) `((device . ,(%trimmed device))) '())
        (if (null? points)
            '()
            `((series . ,(map (lambda (series i)
                                (cons series
                                  (list->vector
                                    (map (lambda (p)
                                           (let ([v (list-ref p i)])
                                             (if (and v (eq? series 'time)) (- v start) v)))
                                      points))))
                           %series (iota (length %series))))))))))

;; Some files have white space before the XML declaration, which XML
;; forbids.
(define (%without-leading-space bytes)
  (let ([n (bytevector-length bytes)])
    (let loop ([i 0])
      (cond
        [(and (< i n) (memv (bytevector-u8-ref bytes i) '(9 10 13 32))) (loop (+ i 1))]
        [(= i 0) bytes]
        [else (let ([rest (make-bytevector (- n i))])
                (bytevector-copy! bytes i rest 0 (- n i))
                rest)]))))

(define (%read bytes)
  (let ([root (xml-document-root (read-xml (%without-leading-space bytes)))])
    (unless (string=? (xml-tag-name root) "TrainingCenterDatabase") (error 'activities-tcx "not a TCX file"))
    (let* ([activities (let ([list (%child root "Activities")]) (if list (%children list "Activity") '()))]
           [recordings (map %recording activities (cdr (iota (+ (length activities) 1))))])
      (when (null? recordings) (error 'activities-tcx activities/store:no-times))
      recordings)))

(tables:set! activities/store:formats "tcx" (activities/store:file-format %read 1))
