#!tuna
(plugin (training screen))
(import (training model) (training figures) (activities store) (activities text) (ui graph))

;; A draw happens after every batch, so nothing is worked out in one.

(define ranges
  '((3-months "3 months" 91) (6-months "6 months" 182) (1-year "1 year" 365) (2-years "2 years" 730) (all "All" #f)))

(define-record-type screen
  (sealed #t)
  (fields today-text newest-text stale? empty? pending figures chart rows footnote? more? thresholds suggestions made without asks
    kinds range first-date))

(define-record-type chart
  (sealed #t)
  (fields fitness fatigue form load form-zero fitness-levels form-levels load-levels months fitness-now fatigue-now form-now load-now
    weekly-load? data))

(define %month-names '#("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))

(define %weekday-names '#("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday"))

(define (%get alist key) (cdr (assq key alist)))

(define (%round v) (exact (round v)))

;; Of the fitness and fatigue as shown, so that the three numbers add up.
(define (%form day) (- (%round (%get day 'fitness)) (%round (%get day 'fatigue))))

(define (%year date) (string->number (substring date 0 4) 10))
(define (%month date) (- (string->number (substring date 5 7) 10) 1))
(define (%day-of-month date) (string->number (substring date 8 10) 10))

(define (%weekday date) (vector-ref %weekday-names (mod (+ (date->day date) 4) 7)))

(define (date-text date year?)
  (let ([word (format "~a ~a" (%day-of-month date) (vector-ref %month-names (%month date)))])
    (if year? (format "~a ~a" word (%year date)) word)))

(define (signed n) (cond [(> n 0) (format "+~a" n)] [(< n 0) (format "−~a" (- n))] [else "0"]))

(define (hours seconds)
  (let ([s (exact (floor seconds))])
    (format "~d:~2,'0d" (div s 3600) (div (mod s 3600) 60))))

(define (%distance metres)
  (if (and metres (> metres 0)) (format "~,1f" (inexact (/ metres (activities/text:length-metres)))) ""))

(define (%climb metres) (if (and metres (> metres 0)) (activities/text:height-text metres) ""))

(define (group-name group)
  (case group
    [(any) "All sports"] [(cycling) "Cycling"] [(running) "Running"] [(rowing) "Rowing"] [(swimming) "Swimming"]
    [(walking) "Walking"]
    [else (activities/text:sport-name group)]))

(define (pace-sport group)
  (case group [(running) 'running] [(swimming) 'pool-swimming] [(rowing) 'rowing] [(walking) 'walking] [else group]))

(define (kind-name kind)
  (case kind
    [(resting-heart-rate) "Resting heart rate"] [(highest-heart-rate) "Highest heart rate"]
    [(heart-rate) "Threshold heart rate"] [(power) "Threshold power"] [(pace) "Threshold pace"]))

(define (value-parts group kind value)
  "Returns the number and the unit of the threshold VALUE as two texts."
  (case kind
    [(power) (values (format "~a" (%round value)) "W")]
    [(pace) (let ([sport (pace-sport group)])
              (values (activities/text:rate-text sport value) (activities/text:rate-unit sport)))]
    [else (values (format "~a" (%round value)) "bpm")]))

(define (value-text group kind value)
  (let-values ([(number unit) (value-parts group kind value)])
    (string-append number " " unit)))

;; ---- the chart

(define (%flvector items)
  (let ([v (make-flvector (length items))])
    (do ([i 0 (+ i 1)] [items items (cdr items)]) ((null? items) v)
      (flvector-set! v i (inexact (car items))))))

;; Round values with room between them, never at an edge but zero.
(define (%levels low high)
  (let* ([span (- high low)]
         [step (or (find (lambda (s) (<= (/ span s) 3.4)) '(5 10 20 25 50 100 200 500 1000 2000 5000)) 10000)])
    (let loop ([v (* step (exact (ceiling (/ low step))))] [out '()])
      (if (>= v high)
          (reverse out)
          (let ([share (/ (- high v) span)])
            (loop (+ v step) (if (or (= v 0) (< 0.07 share 0.93)) (cons (cons (inexact share) (signed v)) out) out)))))))

(define (%positive-levels levels) (remp (lambda (l) (string=? "0" (cdr l))) levels))

(define (%unsigned levels)
  (map (lambda (l) (cons (car l) (let ([t (cdr l)]) (if (char=? #\+ (string-ref t 0)) (substring t 1 (string-length t)) t)))) levels))

(define (%month-ticks from count)
  (let* ([months (/ count 30)]
         [every (cond [(> months 40) 12] [(> months 18) 3] [(> months 7) 2] [else 1])]
         ;; More years than about eight do not fit side by side.
         [years (max 1 (exact (ceiling (/ count 365 8))))]
         ;; A narrow page has room for about six labels.
         [apart (let fit ([apart (if (= every 12) (* 12 years) every)])
                  (if (> (/ months apart) 13/2) (fit (* 2 apart)) apart))]
         [last (max 1 (- count 1))])
    (let loop ([year (%year (day->date from))] [month (%month (day->date from))] [out '()])
      (let* ([day (civil->day year (+ month 1) 1)] [x (/ (- day from) last)]
             [next-month (mod (+ month 1) 12)] [next-year (if (= month 11) (+ year 1) year)])
        (cond
          [(>= x 0.97) (reverse out)]
          [(and (>= day from) (= 0 (mod month every)) (or (< every 12) (= 0 (mod year years))))
           (loop next-year next-month
             (cons (list (inexact x) (if (= month 0) (number->string year) (vector-ref %month-names month)) (= month 0)
                     (not (= 0 (mod (+ (* 12 year) month) apart))))
               out))]
          [else (loop next-year next-month out)])))))

;; Rounded to whole units of the drawing's box, which keeps the screen small.
(define (%load-paths periods from count weekly? top)
  (let ([last (max 1 (- count 1))] [paths (make-eq-hashtable)] [order '()])
    (let ([width (max 1 (%round (* 0.8 (/ (if weekly? 7 1) last) 1000)))])
      (for-each
        (lambda (period)
          (let ([x (%round (* 1000 (/ (max 0 (- (date->day (%get period 'start)) from)) last)))])
            (let stack ([sports (%get period 'sports)] [under 0.0])
              (unless (null? sports)
                (let* ([sport (caar sports)] [height (* 400 (/ (cdar sports) top))]
                       [y (%round (- 400 under height))] [tall (max 1 (- (%round (- 400 under)) y))])
                  (unless (hashtable-ref paths sport #f) (set! order (cons sport order)))
                  (hashtable-update! paths sport
                    (lambda (rects) (cons (format "M~a ~ah~av~ah-~az" x y width tall width) rects))
                    '())
                  (stack (cdr sports) (+ under height)))))))
        periods)
      (map (lambda (sport) (cons sport (apply string-append (reverse (hashtable-ref paths sport '())))))
        (reverse order)))))

;; The places of the days whose values are drawn: every day, or, over more
;; than two years, the last of each week, which ends today.
(define (%drawn count)
  (if (> count 731)
      (let loop ([i (- count 1)] [out '()]) (if (< i 0) out (loop (- i 7) (cons i out))))
      (iota count)))

(define (%make-chart today first range)
  (let* ([total (+ 1 (- today (or first today)))]
         [count (let ([asked (caddr (assq range ranges))]) (min (or asked total) (max total 30)))]
         [from (- today (- count 1))]
         [days (list->vector (training/model:days (day->date from) (day->date today)))]
         [places (%drawn count)]
         [its (map (lambda (i) (vector-ref days i)) places)]
         [of (lambda (name) (map (lambda (d) (%get d name)) its))]
         [fitness (of 'fitness)] [fatigue (of 'fatigue)] [form (of 'form)]
         [along (%flvector places)]
         [top (* 1.08 (max 20 (fold-left max 0 fitness) (fold-left max 0 fatigue)))]
         [low (* 1.1 (min -5 (fold-left min 0 form)))] [high (* 1.1 (max 5 (fold-left max 0 form)))]
         [zero (%round (* 400 (/ high (- high low))))]
         [weekly? (> count 100)]
         [periods (training/model:loads (day->date from) (day->date today) (if weekly? 'week 'day))]
         [load-top (* 1.08 (fold-left (lambda (most p) (max most (%get p 'load))) 50 periods))]
         [newest (vector-ref days (- count 1))])
    (let-values ([(fit-line fit-area) (ui/graph:paths along (%flvector fitness) 0.0 top #f)]
                 [(fat-line fat-area) (ui/graph:paths along (%flvector fatigue) 0.0 top #f)]
                 [(form-line form-area) (ui/graph:paths along (%flvector form) low high #f)])
      (let* ([week-loads (make-hashtable equal-hash equal?)]
             [load-at (lambda (d)
                        (if weekly?
                            (let loop ([ps periods] [found 0.0])
                              (if (or (null? ps) (string>? (%get (car ps) 'start) (%get d 'date)))
                                  found
                                  (loop (cdr ps) (%get (car ps) 'load))))
                            (%get d 'load)))])
        (make-chart
          (cons fit-line fit-area) fat-line (cons form-line (string-append form-line "L1000 " (number->string zero) "L0 " (number->string zero) "Z"))
          (%load-paths periods from count weekly? load-top) zero
          (%unsigned (%positive-levels (%levels 0 top))) (%levels low high) (%unsigned (%positive-levels (%levels 0 load-top)))
          (%month-ticks from count)
          (format "~a" (%round (%get newest 'fitness))) (format "~a" (%round (%get newest 'fatigue))) (signed (%form newest))
          (format "~a" (%round (if weekly? (%get (car (reverse periods)) 'load) (%get newest 'load))))
          weekly?
          (let ([column (lambda (proc) (list->vector (map proc its)))])
            (list (cons "date" (column (lambda (d) (date-text (%get d 'date) #t))))
                  (cons "fit" (column (lambda (d) (format "~a" (%round (%get d 'fitness))))))
                  (cons "fat" (column (lambda (d) (format "~a" (%round (%get d 'fatigue))))))
                  (cons "frm" (column (lambda (d) (signed (%form d)))))
                  (cons "load" (column (lambda (d) (format "~a" (%round (load-at d))))))
                  (cons "at" (list->vector (map (lambda (i) (%round (* 1000 (/ i (max 1 (- count 1)))))) places))))))))))

;; ---- the weeks

(define (%loads totals)
  (let ([count (%get totals 'count)] [without (%get totals 'without-load)])
    (cond
      [(= count 0) (values "" #f)]
      [(= without count) (values "none" #f)]
      [else (values (format "~a" (%round (%get totals 'load))) (and (> without 0) without))])))

(define (%totals totals)
  (let-values ([(load without) (%loads totals)])
    `((time . ,(if (= 0 (%get totals 'count)) #f (hours (%get totals 'time))))
      (distance . ,(%distance (%get totals 'distance)))
      (climb . ,(%climb (%get totals 'climb)))
      (load . ,load)
      (without . ,without))))

(define (%bar week most)
  (map (lambda (entry)
         (list (car entry) (/ (cdr entry) most)
           (format "~a ~a" (activities/text:sport-name (car entry)) (%round (cdr entry)))))
    (sort (lambda (a b) (> (cdr a) (cdr b)))
      (filter (lambda (entry) (> (cdr entry) 0))
        (map (lambda (entry) (cons (car entry) (%get (cdr entry) 'load))) (%get week 'sports))))))

(define (%how workout)
  (cond
    [(%get workout 'replaced-by) "second recording, not counted"]
    [(%get workout 'pending) "not worked out yet"]
    [(not (%get workout 'load)) #f]
    [else (let ([method (%get workout 'method)] [effort (%get workout 'effort)])
            (string-append "from "
              (case method
                [(effort) (format "effort ~a" effort)]
                [(power) "power"] [(heart-rate) "heart rate"] [(pace) "pace"])
              (if (%get workout 'estimated) ", estimated threshold" "")
              (if (and effort (not (eq? method 'effort))) (format "; effort ~a" effort) "")))]))

(define (%workout-row workout)
  (let ([date (%get workout 'date)] [load (%get workout 'load)] [a (%get workout 'activity)]
        [replaced? (and (%get workout 'replaced-by) #t)])
    `(workout
       (key . (workout . ,(%get workout 'id)))
       (id . ,(%get workout 'id))
       (date . ,(format "~a ~a" (substring (%weekday date) 0 3) (%day-of-month date)))
       (name . ,(or (activities/store:activity-name a) (activities/text:sport-name (%get workout 'sport))))
       (sport . ,(%get workout 'sport))
       (time . ,(hours (%get workout 'time)))
       (distance . ,(%distance (%get workout 'distance)))
       (climb . ,(%climb (%get workout 'climb)))
       (load . ,(cond [replaced? ""] [load (format "~a" (%round load))] [else "–"]))
       (how . ,(%how workout))
       (effort . ,(%get workout 'effort))
       (replaced . ,replaced?))))

(define (%week-rows week index open? today-date usual most)
  (let* ([start (%get week 'start)] [total (%get week 'total)]
         [end (day->date (+ 6 (date->day start)))]
         [other-year? (not (= (%year start) (%year today-date)))])
    (append
      (list `(week
               (key . (week . ,start))
               (start . ,start)
               (now . ,(= index 0))
               (label . ,(if (= index 0) "This week" (date-text start other-year?)))
               (span . ,(if (= index 0) (string-append " from " (date-text start #f)) (string-append " to " (date-text end #f))))
               (open . ,open?)
               ,@(%totals total)
               (bar . ,(%bar week most))
               (usual . ,(and (= index 0) usual (/ usual most)))))
      (if (and (= index 0) usual)
          (list `(usual (key . (usual . ,start))
                   (text . ,(format "The four weeks before had a load of ~a on average (the mark on the bar)." (%round usual)))))
          '())
      (if open?
          (let ([workouts (training/model:workouts start end)]
                [sports (%get week 'sports)])
            (append
              (if (> (length sports) 1)
                  (map (lambda (entry)
                         `(sport (key . (sport ,start ,(car entry)))
                            (sport . ,(car entry))
                            (name . ,(activities/text:sport-name (car entry)))
                            (count . ,(%get (cdr entry) 'count))
                            ,@(%totals (cdr entry))))
                    sports)
                  '())
              (map %workout-row workouts)))
          '()))))

(define (%gap-row weeks from to today-date)
  (let ([first (%get (list-ref weeks (- to 1)) 'start)]
        [last (day->date (+ 6 (date->day (%get (list-ref weeks from) 'start))))])
    `(gap (key . (gap . ,first))
       (text . ,(format "~a weeks without workouts, ~a to ~a" (- to from) (date-text first #t) (date-text last #t))))))

(define (%empty-week? week) (= 0 (%get (%get week 'total) 'count)))

(define (%weeks weeks open limit today-date)
  (let* ([all (list->vector weeks)] [total (vector-length all)]
         [before (let loop ([i 1] [sum 0.0])
                   (if (or (> i 4) (>= i total)) sum (loop (+ i 1) (+ sum (%get (%get (vector-ref all i) 'total) 'load)))))]
         [usual (and (> before 0) (/ before 4))]
         ;; Of the weeks with workouts, so that bars after a long rest
         ;; have one to be measured by.
         [most (* 1.02 (fold-left (lambda (most week) (max most (%get (%get week 'total) 'load)))
                         (max 1 (or usual 0))
                         (let take ([weeks (remp %empty-week? weeks)] [n limit])
                           (if (or (null? weeks) (= n 0)) '() (cons (car weeks) (take (cdr weeks) (- n 1)))))))])
    (let loop ([i 0] [end (min limit total)] [out '()] [without? #f])
      (cond
        [(>= i end) (values (apply append (reverse out)) without? (< i total))]
        [else
         (let* ([week (vector-ref all i)]
                [j (let skip ([j i]) (if (and (< j total) (%empty-week? (vector-ref all j))) (skip (+ j 1)) j))])
           (if (and (> i 0) (> (- j i) 1) (< j total))
               (loop j (if (>= j end) (min total (+ j 8)) end) (cons (list (%gap-row weeks i j today-date)) out) without?)
               (loop (+ i 1) end
                 (cons (%week-rows week i (and (member (%get week 'start) open) #t) today-date usual most) out)
                 (or without? (> (%get (%get week 'total) 'without-load) 0)))))]))))

;; ---- the side

(define %group-order '(any cycling running rowing swimming walking))

(define (%group-rank group)
  (let loop ([order %group-order] [i 0]) (cond [(null? order) i] [(eq? group (car order)) i] [else (loop (cdr order) (+ i 1))])))

(define (%kind-rank kind)
  (case kind [(resting-heart-rate) 0] [(highest-heart-rate) 1] [(power) 2] [(heart-rate) 3] [else 4]))

(define (%threshold-groups thresholds)
  (let ([groups (list-sort (lambda (a b) (< (%group-rank a) (%group-rank b)))
                  (fold-left (lambda (out t) (if (memq (%get t 'group) out) out (append out (list (%get t 'group))))) '() thresholds))])
    (map (lambda (group)
           (cons (group-name group)
             (map (lambda (t)
                    (let-values ([(number unit) (value-parts group (%get t 'kind) (%get t 'value))])
                      (list (kind-name (%get t 'kind)) number unit
                        (cond
                          [(not (%get t 'estimated)) (string-append "since " (date-text (%get t 'from) #t))]
                          [(eq? (%get t 'kind) 'resting-heart-rate) "a common value"]
                          [else "estimated"]))))
               (list-sort (lambda (a b) (< (%kind-rank (%get a 'kind)) (%kind-rank (%get b 'kind))))
                 (filter (lambda (t) (eq? group (%get t 'group))) thresholds)))))
      groups)))

(define (%suggestion s)
  (let ([group (%get s 'group)] [kind (%get s 'kind)])
    (list
      (format "Your last months suggest ~a for ~a, now ~a." (value-text group kind (%get s 'estimate))
        (if (eq? kind 'heart-rate)
            (string-append (string-downcase (group-name group)) " threshold heart rate")
            (string-downcase (group-name group)))
        (value-text group kind (%get s 'value)))
      group kind (%get s 'estimate))))

(define %method-names
  '((power . "Power") (heart-rate . "Heart rate") (pace . "Pace") (effort . "Effort you gave") (none . "No load yet")))

(define %asks-shown 6)

(define (%ask-row workout)
  `(ask (key . (ask . ,(%get workout 'id)))
     (id . ,(%get workout 'id))
     (date . ,(date-text (%get workout 'date) #f))
     (name . ,(or (activities/store:activity-name (%get workout 'activity)) (activities/text:sport-name (%get workout 'sport))))
     (effort . ,(%get workout 'effort))))

;; ---- all of it

(define (%days-since date today) (- today (date->day date)))

(define (compute range open limit asking?)
  "Returns the screen for the chart's RANGE, a key of ranges, the weeks OPEN, the dates of their first days, the LIMIT of weeks listed, and ASKING?, whether the workouts without a load are listed to be given efforts."
  (let* ([today-date (training/model:today)] [today (date->day today-date)]
         [newest (training/model:latest 1)] [empty? (null? newest)]
         [newest-date (and (not empty?) (%get (car newest) 'date))]
         [first-date (training/model:first-date)] [first (and first-date (date->day first-date))]
         [weeks (if empty?
                    '()
                    (let* ([this (%get (car (training/model:weeks 1)) 'start)]
                           [n (+ 1 (max 0 (div (+ 6 (- (date->day this) first)) 7)))])
                      (training/model:weeks n)))]
         [chart (and (not empty?) (%make-chart today first range))])
    (let-values ([(rows without? more?) (%weeks weeks open limit today-date)])
      (let* ([year-ago (day->date (- today 364))]
             [used (training/model:methods-used)]
             [without (if empty?
                          '()
                          (filter (lambda (w) (not (or (%get w 'load) (%get w 'replaced-by) (%get w 'pending))))
                            (training/model:workouts year-ago today-date)))]
             [week (and (pair? weeks) (car weeks))])
        (make-screen
          (format "~a, ~a" (%weekday today-date) (date-text today-date #t))
          (and newest-date (date-text newest-date #t))
          (and newest-date (> (%days-since newest-date today) 14))
          empty?
          (training/model:pending)
          (if empty?
              '()
              (let* ([then (car (training/model:days (day->date (- today 28)) (day->date (- today 28))))]
                     [now (car (training/model:days today-date today-date))]
                     [fitness (%round (%get now 'fitness))] [change (- fitness (%round (%get then 'fitness)))]
                     [total (%get week 'total)] [count (%get total 'count)])
                (list (list "Fitness" (format "~a" fitness) #f
                        (if (= change 0) "as four weeks ago" (string-append (signed change) " in four weeks")))
                      (list "Fatigue" (format "~a" (%round (%get now 'fatigue))) #f "load a day, last week or so")
                      (list "Form" (signed (%form now)) #f "fitness less fatigue")
                      (list "This week" (format "~a" (%round (%get total 'load))) "load"
                        (format "~a ~a, ~a" count (if (= count 1) "workout" "workouts") (hours (%get total 'time)))))))
          chart rows without? more?
          (%threshold-groups (training/model:thresholds))
          (map %suggestion (training/model:suggestions))
          (filter values
            (map (lambda (entry)
                   (let ([n (cdr (assq (car entry) used))])
                     (and (> n 0) (cons (cdr entry) (format "~a ~a" n (if (= n 1) "workout" "workouts"))))))
              %method-names))
          (length without)
          (if asking?
              (map %ask-row (list-head without (min %asks-shown (length without))))
              '())
          (training/model:threshold-kinds)
          range first-date)))))

(define (opening-range)
  "Returns 3-months, or, when it holds no workout, the shortest range that holds the newest."
  (let ([newest (training/model:latest 1)])
    (if (null? newest)
        '3-months
        (let ([age (%days-since (%get (car newest) 'date) (date->day (training/model:today)))])
          (car (find (lambda (r) (or (not (caddr r)) (< age (caddr r)))) ranges))))))
