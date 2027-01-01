#!tuna
(import (tuna) (test) (health-life-dashboard) (health store) (health receiver) (tables) (json) (digest) (sqlite))

;; Made-up payloads in the shape the app documents for iPhone and Android.

(define source (tables:ref health/receiver:sources "/life-dashboard"))

(define (phone) (health/store:phone-id (health/store:pair! "/life-dashboard")))

(define iphone (phone))
(define android (phone))

(define (object . pairs) pairs)

(define (array . items) (list->vector items))

(define (read-payload payload) ((health/receiver:source-read source) (json->bytevector payload)))

(define (send! phone . payload)
  (let ([bytes (json->bytevector payload)])
    (health/store:deliver! phone bytes ((health/receiver:source-read source) bytes))))

(define (kind name)
  (find (lambda (k) (string=? (health/store:kind-name k) name)) (health/store:types)))

(define (figures name)
  (let ([k (kind name)])
    (and k (list (health/store:kind-number k) (health/store:kind-second k) (health/store:kind-unit k) (health/store:kind-label k)))))

(define (count-of name) (let ([k (kind name)]) (if k (health/store:kind-count k) 0)))

(define (query sql . arguments)
  (let ([db (sqlite-open (string-append (getenv "HOME") "/.local/share/tuna/health/health.sqlite"))])
    (let ([rows (apply sqlite-rows db sql arguments)])
      (sqlite-close db)
      rows)))

(define (records name)
  (query "select record.number, record.start, record.ended, record.fields from record join type on type.id = record.type
            where type.name = ? order by record.start" name))

(define (at day clock) (format "2026-03-~2,'0dT~a:00Z" day clock))

(define (moment fields) (append fields (list (cons "time" (at 1 "07:00")))))

(define (window fields) (append fields (list (cons "start_time" (at 1 "08:00")) (cons "end_time" (at 1 "09:00")))))

;; Each key, a record of it and the figures stored for it: number, second
;; number, unit and label.
(define documented
  (list
    (list "steps" (window (object '("count" . 1234))) '(1234. #f "count" #f))
    (list "distance" (window (object '("meters" . 1523.5))) '(1523.5 #f "m" #f))
    (list "active_calories" (window (object '("calories" . 245.3))) '(245.3 #f "kcal" #f))
    (list "total_calories" (window (object '("calories" . 1850))) '(1850. #f "kcal" #f))
    (list "speed" (moment (object '("meters_per_second" . 3.2))) '(3.2 #f "m/s" #f))
    (list "floors_climbed" (window (object '("floors" . 3))) '(3. #f "floors" #f))
    (list "elevation_gained" (window (object '("meters" . 40))) '(40. #f "m" #f))
    (list "wheelchair_pushes" (window (object '("count" . 90))) '(90. #f "count" #f))
    (list "power" (moment (object '("watts" . 180))) '(180. #f "W" #f))
    (list "cycling_pedaling_cadence" (moment (object '("rpm" . 85))) '(85. #f "rpm" #f))
    (list "steps_cadence" (moment (object '("steps_per_minute" . 164))) '(164. #f "steps/min" #f))
    (list "exercise" (window (object '("type" . "56") '("title" . "Morning run") '("duration_seconds" . 3600)))
      '(3600. #f "s" "Morning run"))
    (list "planned_exercise" (window (object '("title" . "Tempo run") '("duration_seconds" . 2700) (cons "blocks" (array (object '("repetitions" . 4))))))
      '(2700. #f "s" "Tempo run"))
    (list "weight" (moment (object '("kilograms" . 70.5))) '(70.5 #f "kg" #f))
    (list "height" (moment (object '("meters" . 1.75))) '(1.75 #f "m" #f))
    (list "body_temperature" (moment (object '("celsius" . 36.7))) '(36.7 #f "°C" #f))
    (list "basal_body_temperature" (moment (object '("celsius" . 36.4))) '(36.4 #f "°C" #f))
    (list "body_fat" (moment (object '("percentage" . 18.5))) '(18.5 #f "%" #f))
    (list "lean_body_mass" (moment (object '("kilograms" . 55))) '(55. #f "kg" #f))
    (list "bone_mass" (moment (object '("kilograms" . 3.1))) '(3.1 #f "kg" #f))
    (list "body_water_mass" (moment (object '("kilograms" . 40))) '(40. #f "kg" #f))
    (list "body_mass_index" (moment (object '("kilograms_per_square_meter" . 23.4))) '(23.4 #f "kg/m²" #f))
    (list "waist_circumference" (moment (object '("meters" . 0.82))) '(0.82 #f "m" #f))
    (list "heart_rate" (moment (object '("bpm" . 72))) '(72. #f "bpm" #f))
    (list "resting_heart_rate" (moment (object '("bpm" . 58))) '(58. #f "bpm" #f))
    (list "heart_rate_variability" (moment (object '("heart_rate_variability_millis" . 42.5))) '(42.5 #f "ms" #f))
    (list "blood_pressure" (moment (object '("systolic" . 120) '("diastolic" . 80))) '(120. 80. "mmHg" #f))
    (list "blood_glucose" (moment (object '("mmol_per_liter" . 5.5))) '(5.5 #f "mmol/L" #f))
    (list "oxygen_saturation" (moment (object '("percentage" . 98))) '(98. #f "%" #f))
    (list "respiratory_rate" (moment (object '("rate" . 16))) '(16. #f "breaths/min" #f))
    (list "vo2_max" (moment (object '("vo2_ml_per_min_per_kg" . 46))) '(46. #f "mL/kg/min" #f))
    (list "basal_metabolic_rate" (moment (object '("kilocalories_per_day" . 1600))) '(1600. #f "kcal/day" #f))
    (list "skin_temperature" (moment (object '("delta_celsius" . -0.3) '("baseline_celsius" . 33.5))) '(-0.3 #f "°C" #f))
    (list "sleeping_wrist_temperature" (window (object '("celsius" . 35.1))) '(35.1 #f "°C" #f))
    (list "breathing_disturbances" (window (object '("count" . 6.24))) '(6.24 #f "per hour" #f))
    (list "hydration" (window (object '("liters" . 0.25))) '(0.25 #f "L" #f))
    (list "nutrition" (window (object '("calories" . 450) '("protein_grams" . 25) '("meal_type" . "breakfast"))) '(450. #f "kcal" "breakfast"))
    (list "mindfulness" (window (object '("duration_seconds" . 600) '("title" . "Breathe"))) '(600. #f "s" "Breathe"))
    (list "menstruation_period" (window (object)) '(#f #f #f #f))
    (list "menstruation_flow" (moment (object '("flow" . "medium"))) '(#f #f #f "medium"))
    (list "intermenstrual_bleeding" (moment (object '("source" . "com.example.cycle"))) '(#f #f #f #f))
    (list "ovulation_test" (moment (object '("result" . "positive"))) '(#f #f #f "positive"))
    (list "cervical_mucus" (moment (object '("appearance" . "egg_white") '("sensation" . "medium"))) '(#f #f #f "egg_white"))
    (list "sexual_activity" (moment (object '("protection_used" . "protected"))) '(#f #f #f "protected"))
    (list "time_in_daylight" (window (object '("minutes" . 12))) '(12. #f "min" #f))
    (list "walking_speed" (window (object '("meters_per_second" . 1.3))) '(1.3 #f "m/s" #f))
    (list "walking_step_length" (window (object '("meters" . 0.7))) '(0.7 #f "m" #f))
    (list "walking_asymmetry" (window (object '("percentage" . 2))) '(2. #f "%" #f))
    (list "walking_double_support" (window (object '("percentage" . 28))) '(28. #f "%" #f))
    (list "walking_steadiness" (window (object '("percentage" . 91) '("classification" . "ok"))) '(91. #f "%" "ok"))))

(test "every documented type is stored with its number, unit and label, and sent again adds nothing"
  (define (all)
    (map (lambda (entry) (cons (car entry) (array (cons (cons "uuid" (string-append "u-" (car entry))) (cadr entry)))))
      documented))
  (apply send! iphone '("source" . "healthkit_ios") (cons "timestamp" (at 2 "10:00")) '("sequence" . 1) (all))
  (for-each (lambda (entry) (check-equal? (cons (car entry) (caddr entry)) (cons (car entry) (figures (car entry))))) documented)
  (apply send! iphone '("source" . "healthkit_ios") (cons "timestamp" (at 2 "11:00")) '("sequence" . 2) (all))
  (for-each (lambda (entry) (check-equal? (list (car entry) 1) (list (car entry) (count-of (car entry))))) documented))

(test "the other fields of a record are kept"
  (check-equal? '(#(98. 1772348400000 #f #f)) (records "oxygen_saturation"))
  (check-equal? "{\"protein_grams\":25}" (vector-ref (car (records "nutrition")) 3)))

(test "a record with no id is the same one when sent again, on Android too"
  (define (send sequence)
    (send! android '("source" . "health_connect") (cons "timestamp" (at 3 "10:00")) (cons "sequence" sequence)
      (cons "resting_heart_rate" (array (object '("bpm" . 61) (cons "time" (at 3 "07:00")))))))
  (send 1)
  (send 2)
  (check-equal? 2 (count-of "resting_heart_rate")))

(define (stage name from to uuid)
  (append (if uuid (list (cons "uuid" uuid)) '())
    (object (cons "stage" name) (cons "start_time" from) (cons "end_time" to))))

(define (sleep-payload sequence end duration stages)
  (list '("source" . "healthkit_ios") (cons "timestamp" (at 5 "12:00")) (cons "sequence" sequence)
    (cons "sleep" (array (object '("uuid" . "night-1") (cons "session_end_time" end) (cons "duration_seconds" duration)
                                 (cons "stages" (list->vector stages)))))))

(test "a night has its stages, one that comes back longer replaces it, and a deletion of a stage takes it"
  (apply send! iphone (sleep-payload 10 (at 5 "06:00") 25200 (list (stage "deep" (at 4 "23:00") (at 5 "01:00") "st-1"))))
  (apply send! iphone (sleep-payload 11 (at 5 "07:00") 28800 (list (stage "deep" (at 4 "23:00") (at 5 "01:00") "st-1")
                                                                  (stage "rem" (at 5 "06:00") (at 5 "07:00") "st-2"))))
  (check-equal? 1 (count-of "sleep"))
  (check-equal? '(28800. #f "s" #f) (figures "sleep"))
  (check-equal? '(7200. 3600.) (map (lambda (r) (vector-ref r 0)) (records "sleep_stage")))
  (send! iphone '("source" . "healthkit_ios") (cons "timestamp" (at 5 "13:00")) '("sequence" . 12)
    (cons "deleted_records" (array (object '("type" . "sleep") '("uuid" . "st-2")))))
  (check-equal? 1 (length (records "sleep_stage")))
  (check-equal? 1 (count-of "sleep")))

(test "a session of Android, whose stages have no id, is stored with them"
  (send! android '("source" . "health_connect") (cons "timestamp" (at 7 "12:00")) '("sequence" . 20)
    (cons "sleep" (array (object (cons "session_end_time" (at 7 "06:30")) '("duration_seconds" . 28800)
                                 (cons "stages" (array (stage "light" (at 6 "23:00") (at 7 "01:00") #f)))))))
  (check-equal? 2 (count-of "sleep"))
  (check-equal? 2 (length (records "sleep_stage"))))

(test "rings are known by their day, and the newest of a day replaces the older"
  (define (send sequence kcal)
    (send! iphone '("source" . "healthkit_ios") (cons "timestamp" (at 8 "12:00")) (cons "sequence" sequence)
      (cons "activity_rings" (array (object '("date" . "2026-03-08") (cons "move_kcal" kcal) '("move_goal_kcal" . 500))))))
  (send 30 100)
  (send 32 300)
  (send 31 200)
  (check-equal? 1 (count-of "activity_rings"))
  (check-equal? '(300. #f "kcal" #f) (figures "activity_rings")))

(test "day totals are the phone's, under the type they are the total of"
  (send! iphone '("source" . "healthkit_ios") (cons "timestamp" (at 9 "12:00")) '("sequence" . 40)
    (cons "daily_totals" (array (object '("date" . "2026-03-09") '("steps" . 8421) '("distance_meters" . 6210.4)
                                        '("time_in_daylight_minutes" . 73)))))
  (check-equal? '(("2026-03-09" . 8421.)) (health/store:day-totals "steps" "2026-03-09" "2026-03-09"))
  (check-equal? '(("2026-03-09" . 6210.4)) (health/store:day-totals "distance" "2026-03-09" "2026-03-09"))
  (check-equal? "m" (health/store:kind-unit (kind "distance"))))

(define (bucket-payload sequence value complete?)
  (list '("source" . "healthkit_ios") (cons "timestamp" (at 10 "12:00")) (cons "sequence" sequence)
    (cons "cycling_pedaling_cadence"
          (array (append (object (cons "bucket_start" (at 10 "08:00")) (cons "bucket_end" (at 10 "09:00")) '("sample_count" . 4)
                                 (cons "avg" value) (cons "min" value) (cons "max" value))
                   (if complete? '(("complete" . #t)) '()))))))

(test "a bucket is stored by its window, and a complete one replaces it"
  (apply send! iphone (bucket-payload 50 80 #f))
  (apply send! iphone (bucket-payload 51 90 #f))
  (check-equal? '(85. 8. "rpm" #f) (figures "cycling_pedaling_cadence"))
  (apply send! iphone (bucket-payload 52 88 #t))
  (check-equal? '(88. 4. "rpm" "complete") (figures "cycling_pedaling_cadence")))

(test "a type the app has not documented is kept and listed, and screen time is not taken for records"
  (send! android '("source" . "health_connect") (cons "timestamp" (at 11 "12:00")) '("sequence" . 60)
    (cons "screen_time" (array (object '("date" . "2026-03-11") '("total_screen_time_minutes" . 90))))
    (cons "grip_strength" (array (object '("kilograms_of_force" . 40) '("hand" . "left") (cons "time" (at 11 "07:00"))))))
  (check-equal? '(40. #f "kilograms_of_force" #f) (figures "grip_strength"))
  (check-equal? #f (kind "screen_time")))

(test "a test payload is answered in the form the app checks"
  (let* ([delivery (read-payload (object '("test" . #t) '("source" . "healthkit_ios")))]
         [answer (health/store:delivery-answer delivery)]
         [reply (bytevector->json (string->utf8 (answer "secret" "sha256=abc")))]
         [text (cdr (assoc "answer" reply))]
         [key (hmac sha256 (string->utf8 "secret") (string->utf8 "life-dashboard-response-v1"))])
    (check-equal? 1 (cdr (assoc "life_dashboard_signed" reply)))
    (check-equal? "{\"life_dashboard\":{\"signed_body\":1},\"writeback\":{\"in_reply_to\":\"sha256=abc\"}}" text)
    (check-equal? (health/receiver:signature key (string->utf8 text)) (cdr (assoc "signature" reply)))
    (check-equal? #f (health/store:delivery-keep? delivery))))

(test "the pairing link holds the address and the secret"
  (check-equal? "lifedashboard://pair#v=1&url=https%3A%2F%2Fh.example.org%2Flife-dashboard&secret=ab12&name=Tuna&sources=health_connect"
    ((health/receiver:source-link source) "https://h.example.org/life-dashboard" "ab12")))

(test "a phone paired again doubles no day of rings and no bucket"
  (define (send phone sequence kcal steps)
    (send! phone '("source" . "healthkit_ios") (cons "timestamp" (at 13 "12:00")) (cons "sequence" sequence)
      (cons "activity_rings" (array (object '("date" . "2026-03-13") (cons "move_kcal" kcal))))
      (cons "steps_cadence"
        (array (object (cons "bucket_start" (at 13 "08:00")) (cons "bucket_end" (at 13 "09:00"))
                       (cons "total" steps) '("sample_count" . 4))))))
  (define (stored name)
    (query "select record.number from record join type on type.id = record.type
              where type.name = ? and record.start >= ? order by record.start"
      name 1773360000000))
  (send iphone 70 400 100)
  (send (phone) 71 400 100)
  (check-equal? '((400.) (100.)) (list (vector->list (car (stored "activity_rings"))) (vector->list (car (stored "steps_cadence")))))
  (check-equal? '(1 1) (list (length (stored "activity_rings")) (length (stored "steps_cadence")))))

(test "what is not a payload will never be accepted"
  (for-each
    (lambda (text)
      (check (guard (c [#t (not (not c))]) ((health/receiver:source-read source) (string->utf8 text)) #f)))
    '("not json" "[1,2]" "\"text\"")))
