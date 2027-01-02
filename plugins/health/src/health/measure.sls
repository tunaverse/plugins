#!tuna
(plugin (health measure))
(import (health data) (health parts) (health series) (health graph) (health measures) (health days) (health store)
        (buffers) (document) (views) (haml) (tables) (web))

(tables:define-table click-keymap "Clicks on the page of a health measurement, whose part names what was clicked.")

(define-record-type %model
  (sealed #t)
  (fields span label group back? forward? first last
          big say notes svg levels hits ticks key source heat side night?))

(define %models (make-weak-eq-hashtable))

(define (%model-of who b)
  (or (eq-hashtable-ref %models b #f) (assertion-violation who "not the page of a health measurement" b)))

;; A mark is parted from the next only where there is room.
(define %few-marks 150)

(define (%part span day) (string-append "go:" (symbol->string span) ":" (number->string day)))

(define (%mark part) (views:keymap-mark click-keymap part))

(define (%clock hours)
  "The time of day HOURS after midnight, as 23:05."
  (let ([minutes (mod (exact (round (* (mod hours 24) 60))) 1440)])
    (format "~2,'0d:~2,'0d" (div minutes 60) (mod minutes 60))))

(define (%date day form) (date-text day form))

(define (%best-of points key better)
  (fold-left (lambda (best p) (if (better (key p) (key best)) p best)) (car points) points))

(define (%against value other measure text)
  (and (> other 0)
       (let ([ratio (/ value other)])
         (cond
           [(>= ratio 2) (format "~a times ~a" (number-text ratio (if (< ratio 10) 1 0)) text)]
           [else
            (let ([p (exact (round (* 100 (- ratio 1))))])
              (if (= p 0)
                  (format "the same as ~a" text)
                  (format "~a% ~a than ~a" (abs p)
                    (if (> p 0) (if (measure-counted? measure) "more" "higher") (if (measure-counted? measure) "less" "lower"))
                    text)))]))))

(define (%note . content) (haml (:p content)))

(define (%bold measure value second) (haml (:b (health/parts:figure measure value second))))

(define (%linked day content)
  (haml (:span.health-link ([data-tuna-at (%mark (%part 'day day))]) content)))

(define (%short-date day span)
  (%date day (if (memq span '(five all)) 'month 'day)))

(define (%comparison measure points inside span before from to today average)
  "Returns how AVERAGE, over the days INSIDE the time shown, stands to the time from BEFORE up to it, or #f where either has too few days with data."
  (define (enough? points days) (>= (* 3 (length points)) days))
  (let ([done (remp (lambda (p) (>= (point-day p) today)) inside)])
    (if (eq? span 'day)
        (let ([usual (between points (- from 90) from)])
          (and (pair? done) (enough? usual 90) (%against average (mean (map point-value usual)) measure "usual")))
        (let ([previous (between points before from)])
          (and (not (eq? span 'all)) (enough? done (- to from)) (enough? previous (- from before))
               (%against average (mean (map point-value previous)) measure
                 (case span
                   [(week) "the week before"]
                   [(month) "the month before"]
                   [(year) "the year before"]
                   [else "the 5 years before"])))))))

(define (%says measure name points inside span before from to today)
  "Returns the large figure over SPAN, the words under it and the lines of notes."
  (let* ([done (finished inside today)]
         [counted? (measure-counted? measure)]
         [pressure? (string=? name "blood_pressure")]
         [average (mean (map point-value done))]
         [second (and pressure? (mean (filter values (map point-second done))))]
         [body? (and (eq? (measure-group measure) 'body) (not (eq? span 'day)))]
         [last (car (last-pair inside))]
         [noun (measure-noun measure)]
         [big (if body? (health/parts:figure measure (point-value last) (point-second last)) (health/parts:figure measure average second))]
         [say (cond
                [body? (%date (point-day last) 'year)]
                [(measure-duration? measure) (if (eq? span 'day) "asleep" "asleep a night")]
                [(eq? span 'day)
                 (cond [counted? (if (string=? noun "") "in all" noun)]
                       [(and (point-low last) (< (point-low last) (point-high last))) "on average"]
                       [else "measured"])]
                [(string=? name "exercise") "on days with one"]
                [counted? (if (string=? noun "") "a day" (string-append noun " a day"))]
                [else "on average"])]
         [comparison (and (not pressure?) (%comparison measure points inside span before from to today average))]
         [notes
          (append
            (if (and body? (pair? (cdr inside))) (list (%note (%bold measure average #f) " on average")) '())
            (if comparison (list (%note comparison)) '())
            (if (eq? span 'day)
                '()
                (let ([high (%best-of done (lambda (p) (or (point-high p) (point-value p))) >)]
                      [low (%best-of done (lambda (p) (or (point-low p) (point-value p))) <)]
                      [days (- (min to (+ today 1)) from)])
                  (append
                    (if pressure? '()
                        (list (%note (%linked (point-day high)
                                       (list (%bold measure (or (point-high high) (point-value high)) #f)
                                         (format " ~a, ~a" (cond [(not counted?) "highest"] [(measure-duration? measure) "longest"] [else "most"])
                                           (%short-date (point-day high) span)))))))
                    (if (and (not counted?) (not pressure?))
                        (list (%note (%linked (point-day low)
                                       (list (%bold measure (or (point-low low) (point-value low)) #f)
                                         (format " lowest, ~a" (%short-date (point-day low) span))))))
                        '())
                    (if (and counted? (not (measure-duration? measure)))
                        (list (%note (%bold measure (fold-left + 0 (map point-value inside)) #f) " in all"))
                        '())
                    (if (< (length inside) (* days 0.9))
                        (list (%note (format "on ~a of ~a days" (number-text (length inside) 0) (number-text days 0))))
                        '())))))])
    (values big say notes)))

(define-record-type %plot
  (sealed #t)
  (fields svg levels hits cursor key ticks notes))

(define (%cursor-data marks span measure)
  (list
    (cons "at" (list->vector (map (lambda (m) (min 10000 (exact (round (* 10000 (+ (mark-x m) (/ (mark-width m) 2))))))) marks)))
    (cons "v" (list->vector (map (lambda (m) (figure-text measure (mark-value m) (mark-second m))) marks)))
    (cons "d" (list->vector
                (map (lambda (m)
                       (string-append
                         (if (and (mark-low m) (mark-high m) (> (mark-high m) (mark-low m)))
                             (format "~a – ~a  " (number-text (mark-low m) (measure-places measure))
                               (number-text (mark-high m) (measure-places measure)))
                             "")
                         (cond
                           [(eq? span 'day) (%clock (* (mark-x m) 24))]
                           [(mark-week? m) (string-append "week of " (%date (mark-day m) 'year))]
                           [else (%date (mark-day m) 'week)])))
                  marks)))))

(define (%hits marks span)
  (if (eq? span 'day)
      '()
      (map (lambda (m)
             (list (mark-x m) (mark-width m) (%part (if (mark-week? m) 'month 'day) (mark-day m))
               (if (mark-week? m) (string-append "week of " (%date (mark-day m) 'year)) (%date (mark-day m) 'week))))
        marks)))

(define (%value-plot measure name entry inside span from to today hours)
  (let* ([marks (if (eq? span 'day)
                    (let ([marks (hour-marks measure hours from)])
                      (if (null? marks)
                          (map (lambda (p) (make-mark from 0.5 (/ 1 24) (point-value p) (point-low p) (point-high p) (point-second p) #f '() #f))
                            inside)
                          marks))
                    (marks-of (health/data:entry-points entry) span from to today))]
         [ticks (span-ticks span from to #f)]
         [rules (map car (filter (lambda (t) (> (car t) 0)) ticks))])
    (let-values ([(low0 high0) (value-scale measure marks #f)])
      (let* ([levels (nice-levels high0 (if (measure-counted? measure) 0 low0))]
             [low (if (measure-counted? measure) 0 low0)]
             [high (if (measure-counted? measure) (car (last-pair levels)) high0)]
             [shown (filter (lambda (l) (and (> l low) (< l (* high 1.0001)) (not (and (measure-counted? measure) (= l high))))) levels)]
             [average? (health/parts:average-shown? marks span from to)])
        (make-%plot
          (health/parts:graph-svg "health-graph"
            (cons (haml (:path ([class "health-rule"] [d (rules-path rules (map (lambda (l) (* 100 (y-share l low high))) shown))])))
              (health/parts:series-paths measure marks low high span from to %few-marks "health-fill-page" #t)))
          (map (lambda (l text) (cons (y-share l low high) text)) shown (level-texts shown (measure-places measure)))
          (%hits marks span)
          (and (pair? marks) (%cursor-data marks span measure))
          (append
            (if average?
                (list (haml (:span (:i.health-average-key) "average over " (case span [(month) "a week"] [(year) "4 weeks"] [else "3 months"]))))
                '())
            (if (memq span '(five all))
                (list (haml (:span (if (measure-counted? measure) "a bar is an average day of one week" "a point is one week"))))
                '()))
          (cons ticks (span-ticks span from to #t))
          '())))))

(define %stage-rows '(("awake" . 0) ("rem" . 1) ("light" . 2) ("sleeping" . 2) ("deep" . 3) ("in_bed" . 2)))

(define (%stage-row stage) (cond [(assoc stage %stage-rows) => cdr] [else 2]))

(define %stage-names '(("deep" . "Deep") ("rem" . "REM") ("light" . "Light") ("sleeping" . "Asleep") ("awake" . "Awake") ("in_bed" . "In bed only")))

(define (%stage-dot stage) (haml (:i ([class (string-append "health-stage health-stage-" stage)]))))

(define (%one-night night span)
  (let* ([length (max 1 (* 60 (night-length night)))]
         [stages (remp (lambda (s) (string=? (car s) "in_bed")) (night-segments night))]
         [x (lambda (minutes) (* graph-width (/ minutes length)))]
         [shapes
          (append
            (list (haml (:path ([class "health-rule"] [d "M0 25H1000M0 50H1000M0 75H1000"]))))
            (let loop ([rest stages] [before #f] [out '()])
              (if (null? rest)
                  (reverse out)
                  (let ([s (car rest)])
                    (loop (cdr rest) s
                      (if before
                          (cons (haml (:path ([class "health-step"]
                                              [d (format "M~,1f ~aV~a" (x (cadr s)) (+ (* 25 (%stage-row (car before))) 12.5)
                                                   (+ (* 25 (%stage-row (car s))) 12.5))])))
                            out)
                          out)))))
            (map (lambda (s)
                   (haml (:rect ([class (string-append "health-stage health-stage-" (car s))] [x (format "~,1f" (x (cadr s)))]
                                 [width (format "~,1f" (max 1.5 (x (- (caddr s) (cadr s)))))] [y (+ (* 25 (%stage-row (car s))) 5)]
                                 [height 15]))))
              stages))]
         [bed (night-bed night)]
         [hour-ticks (lambda (every)
                       (let loop ([h (exact (ceiling bed))] [out '()])
                         (if (>= h (+ bed (night-length night)))
                             (reverse out)
                             (loop (+ h every) (cons (cons (/ (- h bed) (night-length night)) (%clock (- h 12))) out)))))])
    (make-%plot
      (health/parts:graph-svg "health-graph" shapes)
      '((0.125 . "Awake") (0.375 . "REM") (0.625 . "Light") (0.875 . "Deep"))
      '() #f '()
      (cons (hour-ticks 1) (hour-ticks 2))
      (cons (%note (%clock (- bed 12)) " – " (%clock (- (+ bed (night-length night)) 12)))
        (map (lambda (stage)
               (%note (%stage-dot (car stage)) (haml (:b (health/parts:figure (measure-of "sleep" "s" #t #f) (cdr stage) #f))) " "
                 (string-downcase (cdr (assoc (car stage) %stage-names)))))
          (filter values (map (lambda (name) (assoc name (night-stages night))) '("deep" "rem" "light" "awake"))))))))

(define (%nights-plot entry inside span from to today)
  (let* ([nights (map point-night inside)]
         [beds (map night-bed nights)]
         [ups (map (lambda (n) (+ (night-bed n) (night-length n))) nights)]
         [low (exact (floor (quantile beds 0.02)))]
         [high (exact (ceiling (quantile ups 0.98)))]
         [y (lambda (hour) (min 100 (max 0 (* 100 (/ (- hour low) (max 1 (- high low)))))))]
         [week? (and (memq span '(five all)) #t)]
         [marks (marks-of (health/data:entry-points entry) span from to today)]
         [width (/ (if week? 7 1) (- to from))]
         [gap (if (<= (length marks) %few-marks) 0.14 0)]
         [paths (make-hashtable string-hash string=?)])
    (define (put! class x top bottom)
      (hashtable-update! paths class
        (lambda (rects)
          (cons (list (* graph-width (+ x (* width gap))) (* graph-width (+ x (* width (- 1 gap)))) (y top) (y bottom)) rects))
        '()))
    (if week?
        (for-each (lambda (m)
                    (let ([ns (mark-nights m)])
                      (put! "sleeping" (mark-x m) (mean (map night-bed ns))
                        (mean (map (lambda (n) (+ (night-bed n) (night-length n))) ns)))))
          marks)
        (for-each (lambda (p)
                    (let* ([n (point-night p)] [x (/ (- (point-day p) from) (- to from))]
                           [segments (night-segments n)])
                      (if (exists (lambda (s) (not (string=? (car s) "in_bed"))) segments)
                          (for-each (lambda (s)
                                      (put! (car s) x (+ (night-bed n) (/ (cadr s) 60)) (+ (night-bed n) (/ (caddr s) 60))))
                            segments)
                          (put! (if (assoc "in_bed" (night-stages n)) "in_bed" "sleeping") x (night-bed n)
                            (+ (night-bed n) (night-length n))))))
          inside))
    (let* ([bed (quantile beds 0.5)] [up (quantile ups 0.5)]
           [levels (let loop ([h (+ low (mod low 2))] [out '()])
                     (if (> h high) (reverse out) (loop (+ h 2) (cons h out))))]
           [ticks (span-ticks span from to #f)]
           [classes (filter (lambda (c) (hashtable-ref paths c #f)) '("deep" "rem" "light" "sleeping" "awake" "in_bed"))]
           [hours (lambda (v) (health/parts:figure (measure-of "sleep" "s" #t #f) v #f))])
      (make-%plot
        (health/parts:graph-svg "health-graph"
          (append
            (list (haml (:path ([class "health-rule"]
                                [d (rules-path (map car (filter (lambda (t) (> (car t) 0)) ticks)) (map y levels))]))))
            (map (lambda (c) (haml (:path ([class (string-append "health-stage health-stage-" c)] [d (rects-path (hashtable-ref paths c '()))]))))
              classes)
            (list (haml (:path ([class "health-usual"] [d (format "M0 ~,2fH1000M0 ~,2fH1000" (y bed) (y up))]))))))
        (map (lambda (h) (cons (/ (y h) 100) (%clock (- h 12)))) levels)
        (%hits marks span)
        (list
          (cons "at" (list->vector (map (lambda (m) (min 10000 (exact (round (* 10000 (+ (mark-x m) (/ (mark-width m) 2))))))) marks)))
          (cons "v" (list->vector (map (lambda (m) (figure-text (measure-of "sleep" "s" #t #f) (mark-value m) #f)) marks)))
          (cons "d" (list->vector
                      (map (lambda (m)
                             (let ([n (mark-nights m)])
                               (string-append
                                 (format "~a – ~a  " (%clock (- (mean (map night-bed n)) 12))
                                   (%clock (- (mean (map (lambda (n) (+ (night-bed n) (night-length n))) n)) 12)))
                                 (if (mark-week? m) (string-append "week of " (%date (mark-day m) 'year)) (%date (mark-day m) 'week)))))
                        marks))))
        (if week?
            '()
            (map (lambda (c) (haml (:span (%stage-dot c) (cdr (assoc c %stage-names))))) classes))
        (cons ticks (span-ticks span from to #t))
        (list (%note (haml (:b (%clock (- bed 12)))) " usual bedtime") (%note (haml (:b (%clock (- up 12)))) " usual waking"))))))

(define (%heat measure points span from to today)
  (let* ([all (map point-value points)]
         [cuts (map (lambda (q) (quantile all q)) '(0.2 0.4 0.6 0.8))]
         [by-year (make-eqv-hashtable)])
    (for-each (lambda (p) (hashtable-update! by-year (day-year (point-day p)) (lambda (l) (cons p l)) '())) points)
    (map (lambda (year) (%heat-year measure year (reverse (hashtable-ref by-year year '())) cuts span from to today))
      (list-sort > (vector->list (hashtable-keys by-year))))))

(define (%heat-cell measure p start offset cuts)
  (let ([n (+ (- (point-day p) start) offset)])
    (haml (:rect ([class (format "health-q~a" (length (filter (lambda (c) (> (point-value p) c)) cuts)))]
                  [x (div n 7)] [y (mod n 7)] [width "0.86"] [height "0.86"]
                  [data-tuna-at (%mark (%part 'day (point-day p)))])
            (:title (format "~a: ~a" (%date (point-day p) 'week) (figure-text measure (point-value p) (point-second p))))))))

(define (%heat-outline from to start offset)
  "The outline of the days from FROM to TO in the year that begins at START: of a day, of one square; of more, of their weeks."
  (let* ([first (+ (- (max from start) start) offset)]
         [last (+ (- (min to (year-start (+ (day-year start) 1))) 1 start) offset)])
    (if (= (- to from) 1)
        (haml (:rect.health-chosen ([x (format "~,2f" (- (div first 7) 0.07))] [y (format "~,2f" (- (mod first 7) 0.07))] [width "1"] [height "1"])))
        (haml (:rect.health-chosen ([x (div first 7)] [y "-0.2"] [width (- (+ (div last 7) 1) (div first 7))] [height "7.26"]))))))

(define (%heat-year measure year points cuts span from to today)
  "The number of the year, its mean and a square for each of its days."
  (let* ([start (year-start year)]
         [offset (weekday start)]
         [chosen? (and (> to start) (< from (year-start (+ year 1))) (not (memq span '(year five all))))])
    (list year
      (health/parts:figure measure (mean (map point-value (finished points today))) #f)
      (haml (:svg ([viewBox "0 0 53.2 7"] [preserveAspectRatio "none"])
              (when chosen? (%heat-outline from to start offset))
              (map (lambda (p) (%heat-cell measure p start offset cuts)) points))))))

(define %weekday-names '#("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
(define %weekday-plurals '#("Mondays" "Tuesdays" "Wednesdays" "Thursdays" "Fridays" "Saturdays" "Sundays"))

(define (%bars measure title amounts names foot-zero? words)
  (let* ([present (filter values amounts)]
         [high (largest present)]
         [low (if foot-zero? 0 (let ([s (smallest present)]) (- s (* 0.06 (abs s)))))]
         [top (let loop ([rest amounts] [i 0]) (if (eqv? (car rest) high) i (loop (cdr rest) (+ i 1))))]
         [n (length amounts)])
    (haml (:section
            (:h2 title)
            (:div.health-bars ([style (format "--health-bars:~a" n)])
              (map (lambda (v name i)
                     (haml (:span ([class (and (= i top) "health-top")]
                                   [title (string-append name ": " (if v (figure-text measure v #f) "nothing"))])
                             (:i ([style (format "block-size:~a%" (if v (max 2 (exact (round (* 100 (/ (- v low) (if (> high low) (- high low) 1))))) ) 0))])))))
                amounts names (iota n)))
            (:div.health-bars.health-bar-names ([style (format "--health-bars:~a" n)])
              (map (lambda (name i) (haml (:span (if (and (> n 7) (> (mod i 6) 0)) "" name)))) names (iota n)))
            (words top high)))))

(define (%side measure name points base span hours)
  (append
    (if (<= (length base) 13)
        '()
        (let ([week (weekday-means base)])
          (if (or (string=? name "blood_pressure")
                  (let ([present (filter values week)])
                    (or (null? present) (< (largest present) (* 1.04 (let ([s (smallest present)]) (if (> s 0) s 1)))))))
              '()
              (list (%bars measure "Through the week" week (vector->list %weekday-names) (measure-counted? measure)
                      (lambda (i v)
                        (%note (format "~a on ~a, "
                                 (cond [(not (measure-counted? measure)) "Highest"] [(measure-duration? measure) "Longest"] [else "Most"])
                                 (vector-ref %weekday-plurals i))
                          (%bold measure v #f))))))))
    ;; An hour-by-hour day is worth drawing only for what is recorded many
    ;; times a day.
    (if (and (> (length base) 13) (pair? hours) (> (length hours) (* 3 (length base))))
        (let ([means (hour-means measure hours)])
          (if (null? (filter values means))
              '()
              (list (%bars measure "Through the day" means (map (lambda (i) (format "~2,'0d:00" i)) (iota 24)) (measure-counted? measure)
                      (lambda (i v)
                        (%note (format "~a from ~a:00 to ~a:00, " (if (measure-counted? measure) "Busiest" "Highest") i (+ i 1))
                          (%bold measure v #f)))))))
        '())
    (list
      (if (measure-counted? measure)
          (haml (:section (:h2 (if (measure-duration? measure) "Longest nights" "Biggest days"))
                  (:ol (map (lambda (p) (%listed measure p))
                         (let ([sorted (list-sort (lambda (a b) (> (point-value a) (point-value b))) points)])
                           (list-head sorted (min 5 (length sorted))))))))
          (haml (:section (:h2 "Newest")
                  (:ol (map (lambda (p) (%listed measure p))
                         (let ([newest (reverse points)]) (list-head newest (min 5 (length newest))))))))))))

(define (%listed measure p)
  (haml (:li.health-link ([data-tuna-at (%mark (%part 'day (point-day p)))])
          (:span (%date (point-day p) 'week)) (:b (health/parts:figure measure (point-value p) (point-second p))))))

(define (%build book name span at end today)
  "The page of the type NAME over the SPAN that holds the day AT, counted back from END, or #f where there is none of it. Pauses."
  (let ([entry (health/data:entry book name)])
    (and entry
      (let* ([measure (health/data:entry-measure entry)]
             [points (health/data:entry-points entry)]
             [first (point-day (car points))]
             [last (point-day (car (last-pair points)))]
             [night? (string=? name "sleep")])
        (let*-values ([(from to) (span-bounds span at end first today)]
                      [(before _) (span-bounds span (- from 1) end first today)])
          (let* ([inside (between points from to)]
                 [base (finished (if (memq span '(day week)) (between points (- to 90) to) inside) today)]
                 [hours (if (and (eq? span 'day) (not night?)) (health/store:hours name from from) '())]
                 [base-hours (if (or night? (<= (length base) 13)) '()
                                 (health/store:hours name (point-day (car base)) (point-day (car (last-pair base)))))]
                 [plot (cond
                         [(null? inside) #f]
                         [(and night? (eq? span 'day) (pair? (night-segments (point-night (car inside)))))
                          (%one-night (point-night (car inside)) span)]
                         [night? (%nights-plot entry inside span from to today)]
                         [else (%value-plot measure name entry inside span from to today hours)])])
            (let-values ([(big say notes)
                          (if (null? inside)
                              (values (haml (:span "–")) "Nothing recorded" '())
                              (%says measure name points inside span before from to today))])
              (let ([notes (if plot (append (if night? (%plot-notes plot) '()) notes) notes)]
                    [heat (%heat measure points span from to today)]
                    [side (%side measure name (finished points today) base span base-hours)])
                (make-%model span (span-label span from to) (measure-group measure)
                  (and (not (eq? span 'all)) (> from first))
                  (and (not (eq? span 'all)) (<= to last))
                  first last big say notes
                  (and plot (%plot-svg plot))
                  (if plot (%plot-levels plot) '())
                  (if plot (%plot-hits plot) '())
                  (if plot (%plot-ticks plot) (cons '() '()))
                  (if plot (%plot-key plot) '())
                  (and plot (%plot-cursor plot) (health/parts:publish (%plot-cursor plot)))
                  heat side night?)))))))))

(define (%withdraw! m) (when (and m (%model-source m)) (web:withdraw! (%model-source m))))

(define (%refuse node edit) #f)

(define (%draw-body node view)
  (let ([m (eq-hashtable-ref %models (views:buffer view) #f)])
    (if m
        (%page node view m)
        '())))

(define (%page node view m)
  (let ([name (document:node-attribute node 'name)]
        [title (document:node-attribute node 'title)])
    (haml (:tuna-health ([id (string-append "health-measure-" (number->string (views:id view)))] ["src" (%model-source m)])
            (:article.health-page.health-one ([data-group (symbol->string (%model-group m))])
              (health/parts:header click-keymap title (%model-label m) (%model-back? m) (%model-forward? m) spans (%model-span m) '())
              (:div.health-main
                (:div.health-margin
                  (:p.health-big (:b (%model-big m)))
                  (:p (%model-say m))
                  (:div.health-notes (%model-notes m)))
                (:div.health-plot
                  (or (%model-svg m) (list))
                  (map (lambda (h)
                         (haml (:span.health-hit ([title (cadddr h)] [data-tuna-at (%mark (caddr h))]
                                                  [style (format "--health-at:~a;--health-wide:~a" (health/parts:percent (car h)) (health/parts:percent (cadr h)))]))))
                    (%model-hits m))
                  (:i.health-cursor)
                  (:span.health-tip)
                  (:div.health-levels
                    (map (lambda (l) (haml (:span ([style (string-append "--health-at:" (health/parts:percent (car l)))]) (cdr l))))
                      (%model-levels m))))
                (:div.health-end))
              (:div.health-axis
                (:span.health-margin)
                (:span.health-plot (health/parts:ticks (car (%model-ticks m)) (cdr (%model-ticks m)))
                  (if (null? (%model-key m)) (list) (haml (:span.health-key (%model-key m)))))
                (:span.health-end))
              (:div.health-lower
                (:section.health-heat
                  (:h2 (if (%model-night? m) "Every night" "Every day")
                    (:small (if (%night-or-counted m name) "stronger is more" "stronger is higher"))
                    (:small.health-mean "average"))
                  (map (lambda (year)
                         (apply (lambda (number mean svg)
                                  (haml (:div.health-year
                                          (:span.health-link ([data-tuna-at (%mark (%part 'year (year-start number)))]) number)
                                          svg
                                          (:b mean))))
                           year))
                    (%model-heat m)))
                (:div.health-side (%model-side m))))))))

(define (%night-or-counted m name)
  (or (%model-night? m) (measure-counted? (measure-of name #f #t #f))))

(define (%draw-root node view) (views:draw-children view node))

(buffers:define-kind %root (content nodes) (consent %refuse) (draw %draw-root))
(buffers:define-kind %body (content atom) (consent %refuse) (draw %draw-body))

(define (make buffer-name type title)
  "Makes a buffer BUFFER-NAME that shows the measurement TYPE under TITLE, empty until it is filled."
  (buffers:make buffer-name
    (%root '() (%body (list (cons 'name type) (cons 'title title))))))

(define (fill! b book type span at end today current?)
  "Shows in B what BOOK holds of TYPE over the SPAN that holds the day AT, counted back from END, unless CURRENT? then returns #f: a newer drawing has been asked for. Pauses."
  (let ([model (%build book type span at end today)])
    (when model
      (if (and (buffers:live? b) (current?))
          (let ([old (eq-hashtable-ref %models b #f)])
            (eq-hashtable-set! %models b model)
            (%withdraw! old))
          (%withdraw! model)))))

(define (filled? b) (and (eq-hashtable-ref %models b #f) #t))

(define (stepped b at way end today)
  "Where the time before B's is, or after it, as span-step tells it, or #f when B offers none."
  (let ([m (%model-of 'health/measure:stepped b)])
    (and (if (< way 0) (%model-back? m) (%model-forward? m))
         (span-step (%model-span m) at way end (%model-first m) today))))

(define (label b)
  "Returns the name of the time B shows, or #f before it is filled."
  (let ([m (eq-hashtable-ref %models b #f)]) (and m (%model-label m))))

(define (forget! b)
  "Lets go of what is published for B."
  (%withdraw! (eq-hashtable-ref %models b #f))
  (eq-hashtable-delete! %models b))
