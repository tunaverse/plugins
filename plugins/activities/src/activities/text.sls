#!tuna
(plugin (activities text))
(import (activities store) (hooks) (options) (tables)
        (only (datetime) zoned-date-time-hour zoned-date-time-minute zoned-date-time-day zoned-date-time-month zoned-date-time-year
              zoned-date-time->plain-date plain-date-weekday))

(hooks:define-hook units-changed "Called after activities/text:units changes.")

(options:define-option units 'metric (lambda (v) (and (memq v '(metric imperial)) #t))
  "metric for kilometres and metres, imperial for miles of 1,609.344 m and feet of 0.3048 m."
  (lambda (v) (units-changed)))

(define (%imperial?) (eq? (units) 'imperial))

(define (%check-number who v) (unless (real? v) (assertion-violation who "not a number" v)))

(define (length-metres) "Returns the metres in the length distances are told in." (if (%imperial?) 1609.344 1000.0))

(define (length-unit) (if (%imperial?) "mi" "km"))

(define (height-metres) "Returns the metres in the length heights are told in." (if (%imperial?) 0.3048 1.0))

(define (height-unit) (if (%imperial?) "ft" "m"))

(define (count n)
  "Returns the number N rounded to a whole one, its thousands parted."
  (%check-number 'activities/text:count n)
  (format "~:d" (exact (round n))))

(define (distance metres)
  (%check-number 'activities/text:distance metres)
  (format "~,1f ~a" (/ metres (length-metres)) (length-unit)))

(define (length-text metres)
  (%check-number 'activities/text:length-text metres)
  (format "~,2f" (inexact (/ metres (length-metres)))))

(define (height-text metres)
  (%check-number 'activities/text:height-text metres)
  (count (/ metres (height-metres))))

(define (%minutes-text seconds) (format "~d:~2,'0d" (div seconds 60) (mod seconds 60)))

(define (clock seconds)
  "Returns SECONDS as minutes and seconds, with hours before them from an hour on."
  (%check-number 'activities/text:clock seconds)
  (let ([s (exact (round seconds))])
    (if (< s 3600)
        (%minutes-text s)
        (format "~d:~2,'0d:~2,'0d" (div s 3600) (mod (div s 60) 60) (mod s 60)))))

(define (%kind sport) (tables:ref activities/store:sports sport))

(define (%rate sport) (let ([kind (%kind sport)]) (if kind (activities/store:sport-kind-rate kind) 'speed)))

(define (pace? sport) "Returns whether SPORT tells its speed as time for a length." (not (eq? (%rate sport) 'speed)))

(define (pace-metres sport)
  "Returns the length a pace of SPORT is told for, in metres."
  (case (%rate sport) [(pace-100) 100.0] [(pace-500) 500.0] [else (length-metres)]))

(define (in-metres? sport)
  "Returns whether SPORT's distances are told in metres, as a rower's are."
  (and (memq (%rate sport) '(pace-100 pace-500)) #t))

;; Slower than this a pace is a stop.
(define %slowest 0.15)

(define (pace seconds)
  "Returns a pace of SECONDS, in minutes however slow."
  (%check-number 'activities/text:pace seconds)
  (%minutes-text (exact (round seconds))))

(define (rate-text sport speed)
  "Returns SPEED, in metres a second, as SPORT tells it, without its unit."
  (%check-number 'activities/text:rate-text speed)
  (cond
    [(not (pace? sport)) (format "~,1f" (inexact (/ (* 3600 speed) (length-metres))))]
    [(> speed %slowest) (pace (/ (pace-metres sport) speed))]
    [else "–"]))

(define (rate-unit sport)
  (case (%rate sport)
    [(speed) (if (%imperial?) "mph" "km/h")]
    [(pace-100) "/100 m"]
    [(pace-500) "/500 m"]
    [else (string-append "/" (length-unit))]))

(define (rate-name sport) (if (pace? sport) "Pace" "Speed"))

(define (cadence-text sport turns)
  "Returns a cadence of TURNS a minute as SPORT counts it; a runner's two feet are counted, and a device counts one."
  (%check-number 'activities/text:cadence-text turns)
  (count (if (steps? sport) (* 2 turns) turns)))

(define (%cadence sport) (let ([kind (%kind sport)]) (if kind (activities/store:sport-kind-cadence kind) 'turns)))

(define (steps? sport) (eq? (%cadence sport) 'steps))

(define (cadence-unit sport) (if (steps? sport) "spm" "/min"))

(define (cadence-name sport) (if (eq? (%cadence sport) 'strokes) "Stroke rate" "Cadence"))

(define (sport-name sport)
  (unless (symbol? sport) (assertion-violation 'activities/text:sport-name "not a symbol" sport))
  (let ([kind (%kind sport)]) (if kind (activities/store:sport-kind-label kind) (symbol->string sport))))

(define (%noun sport) (let ([kind (%kind sport)]) (if kind (activities/store:sport-kind-noun kind) (symbol->string sport))))

(define (%first-word text)
  (let loop ([i 0])
    (if (or (= i (string-length text)) (char=? #\space (string-ref text i))) (substring text 0 i) (loop (+ i 1)))))

(define (sport-word sport)
  "Returns SPORT in one word, as a list tells it, or the empty text for an activity of no known sport."
  (if (eq? sport 'other)
      ""
      (let ([word (%first-word (%noun sport))])
        (if (string=? word "") word (string-append (string-upcase (substring word 0 1)) (substring word 1 (string-length word)))))))

(define %weekdays '#("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(define %months
  '#("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))

(define (weekday when) (vector-ref %weekdays (- (plain-date-weekday (zoned-date-time->plain-date when)) 1)))

(define (short name) "Returns the first three letters of the NAME of a day or a month." (substring name 0 3))

(define (month when) (vector-ref %months (- (zoned-date-time-month when) 1)))

(define (date-and-time when)
  (format "~a, ~a ~a ~a, ~2,'0d:~2,'0d" (weekday when) (zoned-date-time-day when) (month when) (zoned-date-time-year when)
    (zoned-date-time-hour when) (zoned-date-time-minute when)))

(define (short-date when) (format "~a ~a ~a" (zoned-date-time-day when) (short (month when)) (zoned-date-time-year when)))

(define (%time-of-day hour)
  (cond
    [(or (< hour 4) (>= hour 21)) "Night"]
    [(< hour 11) "Morning"]
    [(< hour 14) "Midday"]
    [(< hour 17) "Afternoon"]
    [else "Evening"]))

(define (title a)
  "Returns what activity A is called: its name, else one made from the hour it started and its sport."
  (or (activities/store:activity-name a)
      (format "~a ~a" (%time-of-day (zoned-date-time-hour (activities/store:activity-local-start a)))
        (%noun (activities/store:activity-sport a)))))
