#!tuna
(plugin health-life-dashboard)
(import (health store) (health receiver) (json) (digest) (datetime) (tables))

;; The app's payload, from its docs/webhook.md for Android and for iPhone.

(define %path "/life-dashboard")

;; Each key's number field and unit, then the fields that may name what was
;; recorded, the first present winning.
(define %types
  '(("steps" "count" "count")
    ("distance" "meters" "m")
    ("active_calories" "calories" "kcal")
    ("total_calories" "calories" "kcal")
    ("speed" "meters_per_second" "m/s")
    ("floors_climbed" "floors" "floors")
    ("elevation_gained" "meters" "m")
    ("wheelchair_pushes" "count" "count")
    ("power" "watts" "W")
    ("cycling_pedaling_cadence" "rpm" "rpm")
    ("steps_cadence" "steps_per_minute" "steps/min")
    ("exercise" "duration_seconds" "s" "name" "title" "type")
    ("planned_exercise" "duration_seconds" "s" "title" "name" "type")
    ("weight" "kilograms" "kg")
    ("height" "meters" "m")
    ("body_temperature" "celsius" "°C")
    ("basal_body_temperature" "celsius" "°C")
    ("body_fat" "percentage" "%")
    ("lean_body_mass" "kilograms" "kg")
    ("bone_mass" "kilograms" "kg")
    ("body_water_mass" "kilograms" "kg")
    ("body_mass_index" "kilograms_per_square_meter" "kg/m²")
    ("waist_circumference" "meters" "m")
    ("heart_rate" "bpm" "bpm")
    ("resting_heart_rate" "bpm" "bpm")
    ("heart_rate_variability" "heart_rate_variability_millis" "ms")
    ("blood_pressure" "systolic" "mmHg")
    ("blood_glucose" "mmol_per_liter" "mmol/L")
    ("oxygen_saturation" "percentage" "%")
    ("respiratory_rate" "rate" "breaths/min")
    ("vo2_max" "vo2_ml_per_min_per_kg" "mL/kg/min")
    ("basal_metabolic_rate" "kilocalories_per_day" "kcal/day")
    ("skin_temperature" "delta_celsius" "°C")
    ("sleeping_wrist_temperature" "celsius" "°C")
    ("breathing_disturbances" "count" "per hour")
    ("sleep" "duration_seconds" "s")
    ("hydration" "liters" "L")
    ("nutrition" "calories" "kcal" "name" "meal_type")
    ("mindfulness" "duration_seconds" "s" "title")
    ("menstruation_period" #f #f)
    ("menstruation_flow" #f #f "flow")
    ("intermenstrual_bleeding" #f #f)
    ("ovulation_test" #f #f "result")
    ("cervical_mucus" #f #f "appearance")
    ("sexual_activity" #f #f "protection_used")
    ("activity_rings" "move_kcal" "kcal")
    ("time_in_daylight" "minutes" "min")
    ("walking_speed" "meters_per_second" "m/s")
    ("walking_step_length" "meters" "m")
    ("walking_asymmetry" "percentage" "%")
    ("walking_double_support" "percentage" "%")
    ("walking_steadiness" "percentage" "%" "classification")))

;; The keys of daily_totals, the type each is the total of and its unit.
(define %totals
  '(("steps" "steps" "count")
    ("distance_meters" "distance" "m")
    ("active_calories" "active_calories" "kcal")
    ("total_calories" "total_calories" "kcal")
    ("floors_climbed" "floors_climbed" "floors")
    ("elevation_gained_meters" "elevation_gained" "m")
    ("wheelchair_pushes" "wheelchair_pushes" "count")
    ("time_in_daylight_minutes" "time_in_daylight" "min")))

(define %not-records
  '("deleted_records" "deletions_unavailable" "daily_totals" "screen_time"))

(define (%object? v) (and (list? v) (for-all pair? v)))

(define (%objects v) (if (vector? v) (filter %object? (vector->list v)) '()))

(define (%ref object name)
  (cond [(assoc name object) => cdr] [else #f]))

(define (%string object name)
  (let ([v (%ref object name)]) (and (string? v) v)))

(define (%number object name)
  (let ([v (%ref object name)]) (and (real? v) v)))

(define (%ms text)
  (let ([i (and (string? text) (rfc3339->instant text))])
    (and i (+ (* 1000 (instant-seconds i)) (div (instant-nanosecond i) 1000000)))))

(define (%time object name) (%ms (%ref object name)))

(define (%without object names)
  (remp (lambda (p) (member (car p) names)) object))

(define (%options . pairs) (filter cdr pairs))

;; A record with no id of its own is known by what it holds, so that sent
;; again it is the same one.
(define (%uid object)
  (or (%string object "uuid")
      (let ([bytes (digest sha256 (json->bytevector object))])
        (format "sha256:~{~2,'0x~}" (bytevector->u8-list bytes)))))

(define-record-type (%context %make-context %context?)
  (sealed #t)
  (fields built zone iphone?))

(define (%zone object context)
  (let ([metadata (%ref object "metadata")])
    (or (and metadata (%object? metadata)
             (or (%string metadata "zone_offset") (%string metadata "start_zone_offset")))
        (%context-zone context))))

(define (%spec type) (assoc type %types))

(define (%record type object context)
  (let* ([spec (%spec type)]
         [numbers (filter (lambda (p) (real? (cdr p))) object)]
         ;; An unknown type with one number is measured by it.
         [number-key (if spec (cadr spec) (and (= (length numbers) 1) (car (car numbers))))]
         [unit (if spec (caddr spec) number-key)]
         [number (and number-key (%number object number-key))]
         [label-key (and spec (find (lambda (k) (%string object k)) (cdddr spec)))]
         [second (and (equal? type "blood_pressure") (%number object "diastolic"))]
         [time (%time object "time")]
         [start-time (%time object "start_time")]
         [end (%time object "end_time")]
         [used (filter values
                 (list "uuid" (and (%string object "source") "source") (and time "time") (and start-time "start_time")
                       (and end "end_time") (and number number-key) label-key (and second "diastolic")))])
    (health/store:sample type (%uid object) (or time start-time end (%context-built context))
      (%options (cons 'end end) (cons 'zone (%zone object context)) (cons 'app (%string object "source"))
        (cons 'number number) (cons 'second second) (cons 'unit unit)
        (cons 'label (and label-key (%string object label-key)))
        (cons 'fields (%without object used))
        (cons 'supersedes (and (equal? type "menstruation_period") (%context-iphone? context)))))))

(define (%stage object session-uid session-start app context)
  (let* ([start (%time object "start_time")]
         [end (%time object "end_time")]
         [at (or start session-start)])
    (health/store:sample "sleep_stage" (or (%string object "uuid") (format "~a/~a" session-uid at)) at
      (%options (cons 'end end) (cons 'zone (%zone object context)) (cons 'app (or (%string object "source") app))
        (cons 'number (or (%number object "duration_seconds") (and start end (div (- end start) 1000))))
        (cons 'unit "s") (cons 'label (%string object "stage"))
        (cons 'fields (%without object (filter values (list "uuid" "source" (and start "start_time") (and end "end_time")
                                                        "stage" "duration_seconds"))))))))

;; A session's start is its end less its duration. Its id on an iPhone is
;; derived from its earliest stage, so a night that gains one is renamed.
(define (%sleep object context)
  (let* ([end (%time object "session_end_time")]
         [duration (%number object "duration_seconds")]
         [start (if (and end duration) (- end (exact (round (* 1000 duration)))) (or end (%context-built context)))]
         [uid (%uid object)]
         [app (%string object "source")])
    (health/store:sample "sleep" uid start
      (%options (cons 'end end) (cons 'zone (%zone object context)) (cons 'app app)
        (cons 'number duration) (cons 'unit "s")
        (cons 'fields (%without object (filter values (list "uuid" (and app "source") (and end "session_end_time")
                                                        (and duration "duration_seconds") "stages"))))
        (cons 'children (map (lambda (stage) (%stage stage uid start app context)) (%objects (%ref object "stages"))))
        (cons 'supersedes (%context-iphone? context))))))

;; The rings have no id: a day is known by its date. Noon UTC falls in that
;; day in nearly every zone.
(define (%rings object context)
  (let* ([date (%string object "date")]
         [noon (and date (%ms (string-append date "T12:00:00Z")))]
         [minutes? (not (%number object "move_kcal"))]
         [number-key (if minutes? "move_minutes" "move_kcal")]
         [number (%number object number-key)])
    (if (not noon)
        (%record "activity_rings" object context)
        (health/store:sample "activity_rings" date noon
          (%options (cons 'zone (%context-zone context)) (cons 'number number)
            (cons 'unit (if (and minutes? number) "min" "kcal"))
            (cons 'fields (%without object (if number (list "date" number-key) (list "date")))))))))

;; A bucket stands for a window of a series and has no id. One that is
;; complete replaces what is stored for its window; the others add to it.
(define (%bucket type object context)
  (let ([start (%time object "bucket_start")]
        [end (%time object "bucket_end")]
        [spec (%spec type)]
        [total (%number object "total")]
        [sources (%ref object "sources")]
        [complete? (eq? #t (%ref object "complete"))])
    (health/store:sample type (format "bucket/~a" start) start
      (%options (cons 'end end) (cons 'zone (%context-zone context))
        (cons 'app (and (vector? sources) (= (vector-length sources) 1) (string? (vector-ref sources 0))
                        (vector-ref sources 0)))
        (cons 'number (or total (%number object "avg")))
        (cons 'low (%number object "min")) (cons 'high (%number object "max"))
        (cons 'second (%number object "sample_count"))
        (cons 'unit (and spec (caddr spec)))
        (cons 'label (and complete? "complete"))
        (cons 'fields (%without object (list "bucket_start" "bucket_end" "total" "avg" "min" "max" "sample_count")))
        (cons 'combine (not complete?))))))

(define (%sample type object context)
  (cond
    [(%time object "bucket_start") (%bucket type object context)]
    [(equal? type "sleep") (%sleep object context)]
    [(equal? type "activity_rings") (%rings object context)]
    [else (%record type object context)]))

(define (%samples payload context)
  (apply append
    (map (lambda (entry)
           (if (member (car entry) %not-records)
               '()
               (map (lambda (object) (%sample (car entry) object context)) (%objects (cdr entry)))))
      payload)))

;; A sleep deletion names a session or one of its stages.
(define (%deletions payload)
  (apply append
    (map (lambda (object)
           (let ([type (%string object "type")] [uid (%string object "uuid")])
             (cond
               [(not (and type uid)) '()]
               [(equal? type "sleep") (list (cons type uid) (cons "sleep_stage" uid))]
               [else (list (cons type uid))])))
      (%objects (%ref payload "deleted_records")))))

(define (%day-totals payload)
  (apply append
    (map (lambda (day)
           (let ([date (%string day "date")])
             (if (not date)
                 '()
                 (filter values
                   (map (lambda (p)
                          (and (real? (cdr p))
                               (let ([known (assoc (car p) %totals)])
                                 (if known
                                     (list (cadr known) date (cdr p) (caddr known))
                                     (list (car p) date (cdr p) #f)))))
                     day)))))
      (%objects (%ref payload "daily_totals")))))

;; The app confirms a pairing by an answer to its test signed with a key
;; derived from the secret, so that no request can be played back as an
;; answer. life_dashboard must hold no writeback number: with one the app
;; takes this for its Home Assistant integration, and from then on counts
;; an empty reply to a delivery as lost.
(define (%answer secret request-signature)
  (let ([answer (json->string
                  `(("life_dashboard" ("signed_body" . 1)) ("writeback" ("in_reply_to" . ,request-signature))))]
        [key (hmac sha256 (string->utf8 secret) (string->utf8 "life-dashboard-response-v1"))])
    (json->string
      `(("life_dashboard_signed" . 1) ("answer" . ,answer)
        ("signature" . ,(health/receiver:signature key (string->utf8 answer)))))))

(define (%read body)
  (let ([payload (guard (c [(json-error? c) (health/receiver:refuse "not JSON")])
                   (bytevector->json body))])
    (unless (%object? payload) (health/receiver:refuse "not a JSON object"))
    (let ([device (%string payload "source")])
      (if (eq? #t (%ref payload "test"))
          (health/store:test-delivery device %answer)
          (let* ([built (or (%time payload "timestamp")
                            (let ([now (current-time 'time-utc)]) (* 1000 (time-second now))))]
                 ;; The zone of the phone when it built this is no guide to
                 ;; where it was when it recorded what a backfill sends.
                 [zone (and (not (eq? #t (%ref payload "backfill"))) (%string payload "timezone"))]
                 [context (%make-context built zone (equal? device "healthkit_ios"))]
                 [sequence (%ref payload "sequence")])
            (health/store:delivery built (and (fixnum? sequence) sequence) device (%samples payload context)
              (%deletions payload) (%day-totals payload)))))))

(define (%encode text)
  (let-values ([(out take) (open-string-output-port)])
    (for-each (lambda (byte)
                (let ([c (integer->char byte)])
                  (if (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (memv c '(#\- #\. #\_ #\~)))
                      (put-char out c)
                      (format out "%~:@(~2,'0x~)" byte))))
      (bytevector->u8-list (string->utf8 text)))
    (take)))

;; The app's own scheme opens it from a page on the phone; an https link
;; would open a web page first. A code that lists no sources also takes
;; screen time.
(define (%link url secret)
  (string-append "lifedashboard://pair#v=1&url=" (%encode url) "&secret=" (%encode secret)
    "&name=Tuna&sources=health_connect"))

(tables:set! health/receiver:sources %path (health/receiver:source "Life Dashboard" "Health Data for Home Assistant" %read %link))
