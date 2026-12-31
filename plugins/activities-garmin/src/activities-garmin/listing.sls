#!tuna
(plugin (activities-garmin listing))
(import (json))

(define-record-type (%workout %make-workout workout?)
  (sealed #t)
  (fields (immutable id workout-id) (immutable start workout-start) (immutable local workout-local) (immutable name workout-name)
          (immutable sport workout-sport) (immutable said workout-said) (immutable summary workout-summary)))

;; Days from 1970-01-01 of a date of the Gregorian calendar.
(define (%days year month day)
  (let* ([y (if (<= month 2) (- year 1) year)]
         [era (div y 400)]
         [yoe (mod y 400)]
         [doy (+ (div (+ (* 153 (mod (+ month 9) 12)) 2) 5) (- day 1))]
         [doe (+ (* yoe 365) (div yoe 4) (- (div yoe 100)) doy)])
    (+ (* era 146097) doe -719468)))

(define (%digits text from to)
  (and (for-all char-numeric? (string->list (substring text from to)))
       (string->number (substring text from to))))

(define (%seconds text)
  "Returns the seconds from 1970 of TEXT, yyyy-MM-dd HH:mm:ss, or #f."
  (and (string? text)
       (>= (string-length text) 19)
       (let ([year (%digits text 0 4)] [month (%digits text 5 7)] [day (%digits text 8 10)]
             [hour (%digits text 11 13)] [minute (%digits text 14 16)] [second (%digits text 17 19)])
         (and year month day hour minute second
              (+ (* 86400 (%days year month day)) (* 3600 hour) (* 60 minute) second)))))

(define (%field object name)
  (let ([found (and (list? object) (assoc name object))])
    (and found (not (eq? (cdr found) 'null)) (cdr found))))

(define (%text object name)
  (let ([v (%field object name)])
    (and (string? v) (exists (lambda (c) (not (char-whitespace? c))) (string->list v)) v)))

(define (%number object name)
  (let ([v (%field object name)])
    (and (real? v) (< (abs v) 1e18) v)))

(define (%sport key)
  (case (string->symbol (or key "other"))
    [(running street_running obstacle_run virtual_run) 'running]
    [(trail_running ultra_run) 'trail-running]
    [(track_running) 'track-running]
    [(treadmill_running indoor_running) 'treadmill-running]
    [(cycling road_biking recumbent_cycling touring_cycling road_cycling e_bike_fitness) 'cycling]
    [(mountain_biking downhill_biking e_bike_mountain) 'mountain-biking]
    [(gravel_cycling cyclocross) 'gravel-cycling]
    [(indoor_cycling) 'indoor-cycling]
    [(virtual_ride) 'virtual-cycling]
    [(walking casual_walking speed_walking) 'walking]
    [(hiking) 'hiking]
    [(lap_swimming) 'pool-swimming]
    [(open_water_swimming) 'open-water-swimming]
    [(rowing) 'rowing]
    [(indoor_rowing) 'indoor-rowing]
    [(strength_training) 'strength]
    [(yoga) 'yoga]
    [else 'other]))

(define (%zone seconds)
  (and seconds (not (= seconds 0)) (= 0 (mod seconds 900)) (<= (abs seconds) (* 14 3600))
       (let ([minutes (div (abs seconds) 60)])
         (format "~a~2,'0d:~2,'0d" (if (< seconds 0) "-" "+") (div minutes 60) (mod minutes 60)))))

;; Rounded, so that a figure a server computes anew each time stays itself.
(define (%rounded v) (if (exact? v) v (/ (round (* v 1000.0)) 1000.0)))

(define (%summary object id sport start local)
  (let ([pair (lambda (key name) (let ([v (%number object name)]) (and v (cons key (%rounded v)))))])
    (json->string
      (filter values
        (list
          (cons "id" id)
          (cons "sport" (symbol->string sport))
          (cons "start" start)
          (let ([zone (%zone (and local (- local start)))]) (and zone (cons "zone" zone)))
          (or (pair "elapsed" "elapsedDuration") (pair "elapsed" "duration"))
          (pair "timer" "duration")
          (pair "moving" "movingDuration")
          (pair "distance" "distance")
          (pair "climb" "elevationGain")
          (pair "descent" "elevationLoss")
          (pair "heart-rate" "averageHR")
          (let ([steps (%number object "averageRunningCadenceInStepsPerMinute")])
            (if steps
                ;; Activities counts turns of one foot.
                (cons "cadence" (%rounded (/ steps 2.0)))
                (pair "cadence" "averageBikingCadenceInRevPerMinute")))
          (pair "power" "avgPower"))))))

(define (%decimal n digits)
  (if (and (integer? n) (= digits 0))
      (format "~:d" (exact n))
      (let ([text (format "~,vf" digits (inexact n))])
        (if (> digits 0)
            (let loop ([end (string-length text)])
              (case (string-ref text (- end 1))
                [(#\0) (loop (- end 1))]
                [(#\.) (substring text 0 (- end 1))]
                [else (substring text 0 end)]))
            (format "~:d" (exact (round n)))))))

(define (%clock seconds)
  (let ([s (exact (round seconds))])
    (if (< s 3600)
        (format "~d:~2,'0d" (div s 60) (mod s 60))
        (format "~d:~2,'0d:~2,'0d" (div s 3600) (mod (div s 60) 60) (mod s 60)))))

(define (%words text)
  (let ([text (string-downcase (list->string (map (lambda (c) (if (char=? c #\_) #\space c)) (string->list text))))])
    (string-append (string (char-upcase (string-ref text 0))) (substring text 1 (string-length text)))))

;; Each a name, the field of Garmin's list and how it is written.
(define %figures
  `(("Aerobic training effect" "aerobicTrainingEffect" 1 "")
    ("Anaerobic training effect" "anaerobicTrainingEffect" 1 "")
    ("Training load" "activityTrainingLoad" 0 "")
    ("Training stress score" "trainingStressScore" 1 "")
    ("Intensity factor" "intensityFactor" 2 "")
    ("VO2 max" "vO2MaxValue" 1 " mL/kg/min")
    ("Calories" "calories" 0 " kcal")
    ("Steps" "steps" 0 "")
    ("Max 20-minute power" "max20MinPower" 0 " W")
    ("Moderate intensity minutes" "moderateIntensityMinutes" 0 " min")
    ("Vigorous intensity minutes" "vigorousIntensityMinutes" 0 " min")
    ("Estimated sweat loss" "waterEstimated" 0 " mL")
    ("Average respiration" "avgRespirationRate" 0 " breaths/min")
    ("Average stress" "avgStress" 0 "")
    ("SWOLF" "averageSwolf" 0 "")))

(define (%figure-list object)
  (append
    (let ([label (%text object "trainingEffectLabel")])
      (if label (list (cons "Training benefit" (%words label))) '()))
    (filter values
      (map (lambda (row)
             (let ([v (%number object (cadr row))])
               ;; Garmin gives 0 for what it did not work out.
               (and v (not (= v 0)) (cons (car row) (string-append (%decimal v (caddr row)) (cadddr row))))))
        %figures))
    (let ([v (%number object "differenceBodyBattery")])
      (if (and v (not (= v 0)))
          (list (cons "Body battery" (format "~a~a" (if (> v 0) "+" "") (exact (round v)))))
          '()))
    (filter values
      (map (lambda (split)
             (let ([v (%number object (string-append "fastestSplit_" (car split)))])
               (and v (> v 0) (cons (string-append "Fastest " (cdr split)) (%clock v)))))
        '(("1000" . "1 km") ("1609" . "1 mile") ("5000" . "5 km") ("10000" . "10 km") ("21098" . "half marathon")
          ("42195" . "marathon"))))
    (apply append
      (map (lambda (kind)
             (filter values
               (map (lambda (n)
                      (let ([v (%number object (format "~aTimeInZone_~a" (car kind) n))])
                        (and v (> v 0) (cons (format "Time in ~a zone ~a" (cdr kind) n) (%clock v)))))
                 '(1 2 3 4 5 6 7))))
        '(("hr" . "heart rate") ("power" . "power"))))
    (let ([place (%text object "locationName")])
      (if place (list (cons "Location" place)) '()))))

(define (read-workout object)
  "Returns the workout of OBJECT, an entry of Garmin's list as JSON read, or #f when it has no id or start."
  (let* ([id (%field object "activityId")]
         [local (%text object "startTimeLocal")]
         [begin-ms (%number object "beginTimestamp")]
         [start (if (and begin-ms (> begin-ms 0)) (div (exact (round begin-ms)) 1000) (%seconds (%field object "startTimeGMT")))])
    (and (fixnum? id) (> id 0) start
         (let* ([sport (%sport (let ([type (%field object "activityType")]) (%text type "typeKey")))]
                [name (%text object "activityName")])
           (%make-workout id start (or local "") (or name "") sport
             (format "~s" (list name (%text object "description") (%figure-list object)))
             (%summary object id sport start (%seconds local)))))))
