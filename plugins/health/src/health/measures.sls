(library (health measures)
  (export measure-of measure? measure-name measure-label measure-group measure-counted? measure-peaks? measure-unit
          measure-shown measure-duration? measure-places measure-noun groups group-label leading? measure-rank
          number-text figure-parts figure-text convert)
  (import (chezscheme))

  ;; What is known of a type: its name, label, group, whether its days are
  ;; counted and add up or are measured, and how its stored unit is shown.
  ;; FACTOR and SHIFT turn a stored value into a shown one, and PLACES are
  ;; the digits after the point.
  (define-record-type measure
    (sealed #t)
    (fields name label group counted? factor shift places unit-text duration?))

  (define groups '(activity sleep heart body breathing walking nutrition mind cycle other))

  (define (group-label group)
    (case group
      [(activity) "Activity"] [(sleep) "Sleep"] [(heart) "Heart"] [(body) "Body"] [(breathing) "Breathing"]
      [(walking) "Walking"] [(nutrition) "Food and drink"] [(mind) "Mind"] [(cycle) "Cycle"] [else "Other"]))

  (define kilograms->pounds 2.20462262)

  ;; (name label group kind places metric imperial), a system being a unit,
  ;; a factor and perhaps a shift.
  (define %table
    `(("steps" "Steps" activity counted 0 ("steps" 1) ("steps" 1))
      ("distance" "Distance" activity counted 1 ("km" 1/1000) ("mi" ,(/ 1000 1609344)))
      ("floors_climbed" "Floors" activity counted 0 ("floors" 1) ("floors" 1))
      ("active_calories" "Active energy" activity counted 0 ("kcal" 1) ("kcal" 1))
      ("total_calories" "Total energy" activity counted 0 ("kcal" 1) ("kcal" 1))
      ("exercise" "Workouts" activity counted 0 ("min" 1/60) ("min" 1/60))
      ("planned_exercise" "Planned workouts" activity counted 0 ("min" 1/60) ("min" 1/60))
      ("time_in_daylight" "Daylight" activity counted 0 ("min" 1) ("min" 1))
      ("elevation_gained" "Elevation gained" activity counted 0 ("m" 1) ("ft" 3.28083989501))
      ("wheelchair_pushes" "Wheelchair pushes" activity counted 0 ("pushes" 1) ("pushes" 1))
      ("activity_rings" "Move ring" activity counted 0 ("kcal" 1) ("kcal" 1))
      ("speed" "Speed" activity measured 1 ("km/h" 3.6) ("mph" 2.2369362920544))
      ("power" "Power" activity measured 0 ("W" 1) ("W" 1))
      ("cycling_pedaling_cadence" "Cycling cadence" activity measured 0 ("rpm" 1) ("rpm" 1))
      ("steps_cadence" "Step cadence" activity measured 0 ("steps/min" 1) ("steps/min" 1))
      ("basal_metabolic_rate" "Resting energy" activity measured 0 ("kcal/day" 1) ("kcal/day" 1))
      ("sleep" "Sleep" sleep counted 0 ("" 1) ("" 1))
      ("sleeping_wrist_temperature" "Wrist temperature" sleep measured 1 ("°C" 1) ("°F" 1.8 32))
      ("skin_temperature" "Skin temperature" sleep measured 1 ("°C" 1) ("°F" 1.8))
      ("resting_heart_rate" "Resting heart rate" heart measured 0 ("bpm" 1) ("bpm" 1))
      ("heart_rate" "Heart rate" heart measured 0 ("bpm" 1) ("bpm" 1))
      ("heart_rate_variability" "Variability" heart measured 0 ("ms" 1) ("ms" 1))
      ("vo2_max" "VO₂ max" heart measured 1 ("" 1) ("" 1))
      ("blood_pressure" "Blood pressure" heart measured 0 ("mmHg" 1) ("mmHg" 1))
      ("blood_glucose" "Blood glucose" heart measured 1 ("mmol/L" 1) ("mg/dL" 18.0182))
      ("weight" "Weight" body measured 1 ("kg" 1) ("lb" ,kilograms->pounds))
      ("body_fat" "Body fat" body measured 1 ("%" 1) ("%" 1))
      ("lean_body_mass" "Lean mass" body measured 1 ("kg" 1) ("lb" ,kilograms->pounds))
      ("body_mass_index" "Body mass index" body measured 1 ("" 1) ("" 1))
      ("height" "Height" body measured 1 ("cm" 100) ("in" 39.3700787))
      ("bone_mass" "Bone mass" body measured 1 ("kg" 1) ("lb" ,kilograms->pounds))
      ("body_water_mass" "Body water" body measured 1 ("kg" 1) ("lb" ,kilograms->pounds))
      ("waist_circumference" "Waist" body measured 1 ("cm" 100) ("in" 39.3700787))
      ("body_temperature" "Body temperature" body measured 1 ("°C" 1) ("°F" 1.8 32))
      ("basal_body_temperature" "Basal temperature" body measured 2 ("°C" 1) ("°F" 1.8 32))
      ("oxygen_saturation" "Blood oxygen" breathing measured 0 ("%" 1) ("%" 1))
      ("respiratory_rate" "Breathing rate" breathing measured 1 ("/min" 1) ("/min" 1))
      ("breathing_disturbances" "Breathing disturbances" breathing measured 1 ("per hour" 1) ("per hour" 1))
      ("walking_speed" "Walking speed" walking measured 1 ("km/h" 3.6) ("mph" 2.2369362920544))
      ("walking_step_length" "Step length" walking measured 0 ("cm" 100) ("in" 39.3700787))
      ("walking_asymmetry" "Asymmetry" walking measured 1 ("%" 1) ("%" 1))
      ("walking_double_support" "Double support" walking measured 1 ("%" 1) ("%" 1))
      ("walking_steadiness" "Steadiness" walking measured 0 ("%" 1) ("%" 1))
      ("hydration" "Water" nutrition counted 1 ("L" 1) ("fl oz" 33.8140227))
      ("nutrition" "Food energy" nutrition counted 0 ("kcal" 1) ("kcal" 1))
      ("mindfulness" "Mindfulness" mind counted 0 ("min" 1/60) ("min" 1/60))
      ("menstruation_period" "Period" cycle counted 0 ("entries" 1) ("entries" 1))
      ("menstruation_flow" "Flow" cycle counted 0 ("entries" 1) ("entries" 1))
      ("intermenstrual_bleeding" "Spotting" cycle counted 0 ("entries" 1) ("entries" 1))
      ("ovulation_test" "Ovulation tests" cycle counted 0 ("entries" 1) ("entries" 1))
      ("cervical_mucus" "Cervical mucus" cycle counted 0 ("entries" 1) ("entries" 1))
      ("sexual_activity" "Sexual activity" cycle counted 0 ("entries" 1) ("entries" 1))))

  (define (%capitalised name)
    (let ([spaced (list->string (map (lambda (c) (if (char=? c #\_) #\space c)) (string->list name)))])
      (if (string=? spaced "")
          spaced
          (string-append (string (char-upcase (string-ref spaced 0))) (substring spaced 1 (string-length spaced))))))

  (define (measure-of name unit numbers? imperial?)
    "Returns what is known of the type NAME. One nobody has heard of is shown under its own name and UNIT, counted when its records carry no number, as NUMBERS? says."
    (cond
      [(assoc name %table)
       => (lambda (row)
            (let ([system (list-ref row (if imperial? 6 5))])
              (make-measure name (cadr row) (caddr row) (eq? (cadddr row) 'counted) (cadr system)
                (if (pair? (cddr system)) (caddr system) 0) (list-ref row 4) (car system) (string=? name "sleep"))))]
      [else
       (make-measure name (%capitalised name) 'other (not numbers?) 1 0 (if numbers? 1 0)
         (cond [(not numbers?) "entries"] [(or (not unit) (string=? unit name)) ""] [else unit]) #f)]))

  (define (measure-rank name)
    "The place of NAME among the known types, for listing them."
    (let loop ([rows %table] [i 0])
      (cond [(null? rows) i] [(string=? (car (car rows)) name) i] [else (loop (cdr rows) (+ i 1))])))

  (define (leading? measure)
    (and (member (measure-name measure) '("steps" "sleep" "resting_heart_rate" "weight")) #t))

  (define (measure-peaks? measure)
    (and (member (measure-name measure) '("heart_rate" "blood_pressure" "heart_rate_variability" "oxygen_saturation"
                                          "respiratory_rate"))
         #t))

  (define (measure-unit m) (measure-unit-text m))

  ;; The unit beside a figure: a count of steps or floors needs none.
  (define (measure-shown m)
    (let ([unit (measure-unit-text m)])
      (if (member unit '("steps" "floors" "entries")) "" unit)))

  (define (measure-noun m)
    (let ([unit (measure-unit-text m)])
      (if (member unit '("steps" "floors" "entries" "pushes")) unit "")))

  (define (convert measure v)
    "The stored value V in the unit MEASURE is shown in."
    (+ (* v (measure-factor measure)) (measure-shift measure)))

  (define (%grouped whole)
    (let ([text (number->string whole)])
      (let loop ([end (string-length text)] [parts '()])
        (if (> end 3)
            (loop (- end 3) (cons* "," (substring text (- end 3) end) parts))
            (apply string-append (substring text 0 end) parts)))))

  (define (number-text v places)
    "V with PLACES digits after the point, and its thousands set apart."
    (let* ([scale (expt 10 places)]
           [scaled (exact (round (* v scale)))]
           [sign (if (< scaled 0) "-" "")]
           [whole (quotient (abs scaled) scale)])
      (if (= places 0)
          (string-append sign (%grouped whole))
          (let ([digits (number->string (remainder (abs scaled) scale))])
            (string-append sign (%grouped whole) "." (make-string (- places (string-length digits)) #\0) digits)))))

  (define (figure-parts measure v)
    "A figure of the shown value V as a list of pairs of a number and its unit, a duration in hours and minutes."
    (cond
      [(measure-duration? measure)
       (let ([minutes (exact (round (* v 60)))])
         (if (>= minutes 60)
             (list (cons (number->string (div minutes 60)) "h") (cons (number->string (mod minutes 60)) "m"))
             (list (cons (number->string minutes) "m"))))]
      [else (list (cons (number-text v (measure-places measure)) (measure-shown measure)))]))

  (define (figure-text measure v second)
    (let ([parts (figure-parts measure v)])
      (if second
          (string-append (car (car parts)) "/" (number-text second (measure-places measure))
            (if (string=? (cdr (car parts)) "") "" (string-append " " (cdr (car parts)))))
          (let join ([parts parts])
            (let* ([p (car parts)]
                   [unit (cdr p)]
                   [text (if (string=? unit "")
                             (car p)
                             (string-append (car p) (if (member unit '("%" "h" "m" "°C" "°F")) "" " ") unit))])
              (if (null? (cdr parts)) text (string-append text " " (join (cdr parts))))))))))
