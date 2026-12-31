#!tuna
(plugin (training model))
(import (activities store) (activities on-thread) (training figures) (hooks) (options) (tables) (plugins) (sqlite)
        (only (datetime) zoned-date-time-year zoned-date-time-month zoned-date-time-day))

(define %methods '(power heart-rate pace effort))

(define %kinds '(power heart-rate pace resting-heart-rate highest-heart-rate))

(hooks:define-hook changed
  "Called after the workouts, their loads or the thresholds change.")

(define (%settings-changed v) (%invalidate!))

(options:define-option methods '((#t power heart-rate pace effort))
  (lambda (v)
    (and (list? v)
         (for-all (lambda (entry)
                    (and (pair? entry) (or (symbol? (car entry)) (eq? #t (car entry))) (list? (cdr entry))
                         (for-all (lambda (m) (and (memq m %methods) #t)) (cdr entry))))
           v)))
  "Which way of working out a workout's load is tried first. An association list from a sport, or #t for every other sport, to a list of power, heart-rate, pace and effort; the first that has what it needs is used."
  %settings-changed)

(define (%days? v) (and (real? v) (> v 0)))

(options:define-option fitness-days 42 %days? "The days of fitness's exponential mean of daily load." %settings-changed)
(options:define-option fatigue-days 7 %days? "The days of fatigue's exponential mean of daily load." %settings-changed)

(options:define-option first-day-of-week 'monday (lambda (v) (and (memq v weekdays) #t))
  "The day a week of training begins on, such as monday or sunday." %settings-changed)

(options:define-option sex #f (lambda (v) (and (memq v '(#f female male)) #t))
  "female, male or #f; it changes the weight of high heart rates in a load from heart rate by a few percent, and #f counts as male."
  %settings-changed)

(tables:define-table sport-groups
  "Maps a sport to the group whose thresholds it shares; a sport with no entry is a group of its own.")

(tables:define-table pace-rules
  "Maps a group of sports to the pace-rule that makes a load from its pace; a group with no entry has no load from pace.")

(define-record-type (%pace-rule %make-pace-rule pace-rule?)
  (sealed #t)
  (fields (immutable exponent %pace-rule-exponent) (immutable fastest %pace-rule-fastest)))

;; EXPONENT is 2 where going faster costs as in running, and 3 where the
;; resistance of water grows with the square of speed.
(define (pace-rule exponent fastest)
  "Returns a rule for training/model:pace-rules: the load of an hour at a speed is 100 times its share of the threshold speed to the power EXPONENT, and FASTEST, in metres a second, is a speed nobody holds: distance gained faster is left out of the estimate of a threshold, and a workout that averages more gets no load from its pace."
  (unless (and (real? exponent) (> exponent 0)) (assertion-violation 'training/model:pace-rule "not a positive number" exponent))
  (unless (and (real? fastest) (> fastest 0)) (assertion-violation 'training/model:pace-rule "not a speed" fastest))
  (%make-pace-rule exponent fastest))

(define (sport-group sport)
  "Returns the group whose thresholds SPORT shares."
  (unless (symbol? sport) (assertion-violation 'training/model:sport-group "not a sport" sport))
  (or (tables:ref sport-groups sport) sport))

;; ---- the training's own file

(define (%folder) (string-append (plugins:data-folder) "/training"))
(define (%database) (string-append (%folder) "/training.sqlite"))

(define %mutex (make-mutex))
(define %ready? #f)

(define (%make-folder! folder)
  (unless (file-directory? folder)
    (%make-folder! (path-parent folder))
    (guard (c [(file-directory? folder) (void)])
      (mkdir folder #o700))))

;; Raised when summary's shape changes; summaries are then made again.
(define %derived-shape 3)

(define (%set-up!)
  (unless %ready?
    (%make-folder! (%folder))
    (chmod (%folder) #o700)
    (close-port (open-file-output-port (%database)
                  (file-options no-fail no-truncate perm-no-group-read perm-no-group-write
                                perm-no-other-read perm-no-other-write)))
    (%on-database
      (lambda (db)
        (sqlite-execute db "pragma journal_mode = wal")
        (sqlite-call-with-transaction db
          (lambda ()
            (sqlite-execute-script db
              "create table if not exists threshold (
                 sport_group text not null, kind text not null, day integer not null, value real not null,
                 primary key (sport_group, kind, day)) strict, without rowid;
               create table if not exists effort (
                 original text not null, place integer not null, effort integer not null,
                 primary key (original, place)) strict, without rowid;")
            (unless (eqv? %derived-shape (vector-ref (sqlite-row db "pragma user_version") 0))
              (sqlite-execute-script db
                "drop table if exists summary;
                 create table summary (
                   activity integer primary key, key text not null, work text not null, heart20 real, heart_minute real,
                   reaches text not null, heart_low integer, heart_seconds blob) strict;")
              (sqlite-execute db (format "pragma user_version = ~a" %derived-shape))))
          (sqlite-transaction-mode immediate))))
    (set! %ready? #t)))

(define (%on-database proc)
  (let ([db (sqlite-open (%database) (sqlite-open-options read-write))])
    (dynamic-wind
      void
      (lambda () (sqlite-set-busy-timeout! db 5000) (proc db))
      (lambda () (sqlite-close db)))))

;; Every use is on a thread of its own, one at a time, so a slow disk holds
;; no typing and no writer waits inside SQLite.
(define (%with-database proc)
  (activities/on-thread:call
    (lambda () (with-mutex %mutex (%set-up!) (%on-database proc)))))

(define (%doubles v)
  (and v
       (let ([out (make-bytevector (fx* 8 (flvector-length v)))])
         (do ([i 0 (fx+ i 1)]) ((fx= i (flvector-length v)) out)
           (bytevector-ieee-double-set! out (fx* 8 i) (flvector-ref v i) (endianness little))))))

(define (%undoubles bytes)
  (and bytes
       (let ([out (make-flvector (fxquotient (bytevector-length bytes) 8))])
         (do ([i 0 (fx+ i 1)]) ((fx= i (flvector-length out)) out)
           (flvector-set! out i (bytevector-ieee-double-ref bytes (fx* 8 i) (endianness little)))))))

;; ---- what the model holds

(define %thresholds '())
;; Kept by their file's hash and the workout's place in it, so they stay with
;; the file however activities are numbered.
(define %efforts (make-hashtable equal-hash equal?))
(define %summaries (make-eqv-hashtable))
(define %loaded? #f)

(define (%load!)
  (unless %loaded?
    (let-values ([(thresholds efforts summaries)
                  (%with-database
                    (lambda (db)
                      (values
                        (sqlite-rows db "select sport_group, kind, day, value from threshold")
                        (sqlite-rows db "select original, place, effort from effort")
                        (sqlite-rows db "select activity, key, work, heart20, heart_minute, reaches, heart_low, heart_seconds from summary"))))])
      (unless %loaded?
        (set! %thresholds
          (map (lambda (row)
                 (list (string->symbol (vector-ref row 0)) (string->symbol (vector-ref row 1)) (vector-ref row 2) (vector-ref row 3)))
            thresholds))
        (for-each (lambda (row) (hashtable-set! %efforts (cons (vector-ref row 0) (vector-ref row 1)) (vector-ref row 2)))
          efforts)
        (for-each
          (lambda (row)
            (hashtable-set! %summaries (vector-ref row 0)
              (cons (vector-ref row 1)
                    (make-summary (read (open-input-string (vector-ref row 2))) (vector-ref row 3) (vector-ref row 4)
                      (read (open-input-string (vector-ref row 5))) (vector-ref row 6) (%undoubles (vector-ref row 7))))))
          summaries)
        (set! %loaded? #t)))))

(define %activities (make-eqv-hashtable))
(define %changed-ids #t)

(define %wanted 1)
(define %made 0)
(define %last #f)

(define (%read-activities!)
  (let ([ids %changed-ids])
    (set! %changed-ids '())
    (cond
      [(eq? ids #t)
       (guard (c [(not (cancelled? c)) (set! %changed-ids #t) (raise c)])
         (let ([all (activities/store:activities)])
           (hashtable-clear! %activities)
           (for-each (lambda (a) (hashtable-set! %activities (activities/store:activity-id a) a)) all)))]
      [(pair? ids)
       (guard (c [(not (cancelled? c)) (set! %changed-ids #t) (raise c)])
         (for-each
           (lambda (id)
             (let ([a (activities/store:activity id)])
               (if a (hashtable-set! %activities id a) (hashtable-delete! %activities id))))
           ids))])))

;; ---- a workout worked out

(define-record-type (%workout %make-workout %workout?)
  (sealed #t)
  (fields (immutable activity %workout-activity) (immutable day %workout-day) (immutable group %workout-group)
          (immutable summary %workout-summary)
          (mutable replaced-by %workout-replaced-by %workout-replaced-by-set!)
          (mutable effort %workout-effort %workout-effort-set!)
          (mutable load %workout-load %workout-load-set!)
          (mutable method %workout-method %workout-method-set!)
          (mutable threshold %workout-threshold %workout-threshold-set!)
          (mutable estimated? %workout-estimated? %workout-estimated-set!)))

(define-record-type (%snapshot %make-snapshot %snapshot?)
  (sealed #t)
  (fields (immutable workouts %snapshot-workouts) (immutable by-id %snapshot-by-id) (immutable by-day %snapshot-by-day)
          (immutable first %snapshot-first) (immutable last %snapshot-last)
          (immutable quarters %snapshot-quarters) (immutable estimates %snapshot-estimates)
          (immutable thresholds %snapshot-thresholds) (immutable settings %snapshot-settings)))

(define-record-type (%settings %make-settings %settings?)
  (sealed #t)
  (fields (immutable methods %settings-methods) (immutable female? %settings-female?)
          (immutable first-day %settings-first-day) (immutable fitness-days %settings-fitness-days)
          (immutable fatigue-days %settings-fatigue-days) (immutable groups %settings-groups)
          (immutable paces %settings-paces)))

(define (%table->hashtable table)
  (let ([out (make-eq-hashtable)])
    (for-each (lambda (entry) (hashtable-set! out (car entry) (cdr entry))) (tables:entries table))
    out))

(define (%current-settings)
  (%make-settings (methods) (eq? (sex) 'female) (first-day-of-week) (fitness-days) (fatigue-days)
    (%table->hashtable sport-groups) (%table->hashtable pace-rules)))

(define (%group settings sport) (hashtable-ref (%settings-groups settings) sport sport))

(define (%figure a name)
  (let ([v (activities/store:figure a name)]) (and v (> v 0) v)))

(define (%duration a) (or (%figure a 'moving-time) (%figure a 'timer-time) (%figure a 'elapsed-time) 0))

(define (%session-duration a) (or (%figure a 'timer-time) (%figure a 'elapsed-time) 0))

(define (%watts a) (or (%figure a 'weighted-power) (%figure a 'average-power)))

(define (%summary-key settings a)
  (let ([versions (activities/store:activity-versions a)]
        [rule (hashtable-ref (%settings-paces settings) (%group settings (activities/store:activity-sport a)) #f)])
    (format "~s" (list (activities/store:activity-hash a) (activities/store:activity-place a) (car versions) (cdr versions)
                       summary-version (and rule (%pace-rule-fastest rule))))))

(define (%summary-of settings summaries a)
  (let ([kept (hashtable-ref summaries (activities/store:activity-id a) #f)])
    (and kept (string=? (car kept) (%summary-key settings a)) (cdr kept))))

(define (%local-day a)
  (let ([when (activities/store:activity-local-start a)])
    (civil->day (zoned-date-time-year when) (zoned-date-time-month when) (zoned-date-time-day when))))

(define (%greater a b) (cond [(not a) b] [(not b) a] [else (max a b)]))

(define-record-type (%quarter %make-quarter %quarter?)
  (fields (immutable work) (immutable reaches) (mutable heart20) (mutable heart-minute)))

(define (%greater-bests a b)
  (cond [(not a) b] [(not b) a] [else (map %greater a b)]))

(define (%quarters workouts)
  (let ([out (make-eqv-hashtable)])
    (vector-for-each
      (lambda (w)
        (let ([s (%workout-summary w)])
          (when s
            (let* ([q (quarter (%workout-day w))]
                   [its (or (hashtable-ref out q #f)
                            (let ([new (%make-quarter (make-eq-hashtable) (make-eq-hashtable) #f #f)])
                              (hashtable-set! out q new)
                              new))])
              (when (exists values (summary-work s))
                (hashtable-update! (%quarter-work its) (%workout-group w) (lambda (v) (%greater-bests v (summary-work s))) #f))
              (when (exists values (summary-reaches s))
                (hashtable-update! (%quarter-reaches its) (%workout-group w) (lambda (v) (%greater-bests v (summary-reaches s))) #f))
              (%quarter-heart20-set! its (%greater (%quarter-heart20 its) (summary-heart20 s)))
              (%quarter-heart-minute-set! its (%greater (%quarter-heart-minute its) (summary-heart-minute s)))))))
      workouts)
    out))

;; A quarter's estimate is made from it and the three before it, so a
;; workout changes no estimate of an earlier time. Where those show nothing,
;; the nearest before stands in, and before all workouts the first after.
(define (%estimate-for quarters q pick combine)
  (define (of q) (let ([its (hashtable-ref quarters q #f)]) (and its (pick its))))
  (define (window q) (fold-left (lambda (out k) (combine out (of (- q k)))) #f '(0 1 2 3)))
  (or (window q)
      (let-values ([(keys) (hashtable-keys quarters)])
        (let ([having (sort < (filter of (vector->list keys)))])
          (let ([before (filter (lambda (k) (< k q)) having)])
            (cond
              [(pair? before) (window (car (last-pair before)))]
              [(pair? having) (window (car having))]
              [else #f]))))))

(define (%estimator quarters)
  (let ([made (make-hashtable equal-hash equal?)])
    (define (once key thunk)
      (let ([kept (hashtable-ref made key 'none)])
        (if (eq? kept 'none)
            (let ([v (thunk)]) (hashtable-set! made key v) v)
            kept)))
    (lambda (kind group q)
      (once (list kind group q)
        (lambda ()
          (case kind
            [(power)
             (let ([best (%estimate-for quarters q (lambda (its) (hashtable-ref (%quarter-work its) group #f)) %greater-bests)])
               (and best (estimate-power best)))]
            [(pace)
             (let ([best (%estimate-for quarters q (lambda (its) (hashtable-ref (%quarter-reaches its) group #f)) %greater-bests)])
               (and best (critical-rate (filter cdr (map cons reach-windows best)))))]
            [(highest-heart-rate)
             (let ([best (%estimate-for quarters q %quarter-heart-minute %greater)])
               (min 220.0 (inexact (%greater best least-highest-heart-rate))))]
            [(resting-heart-rate) default-resting-heart-rate]
            [(shown-heart-rate)
             (let ([best (%estimate-for quarters q %quarter-heart20 %greater)])
               (and best (estimate-heart best)))]))))))

(define (%set-value thresholds group kind day)
  (let loop ([rest thresholds] [best #f])
    (cond
      [(null? rest) (and best (cadddr best))]
      [else
       (let ([t (car rest)])
         (loop (cdr rest)
           (if (and (eq? (car t) group) (eq? (cadr t) kind) (<= (caddr t) day) (or (not best) (> (caddr t) (caddr best))))
               t
               best)))])))

(define (%threshold thresholds estimate group kind day)
  (let* ([anyone (memq kind '(resting-heart-rate highest-heart-rate))]
         [set (or (%set-value thresholds (if anyone 'any group) kind day)
                  (and (eq? kind 'heart-rate) (%set-value thresholds 'any kind day)))])
    (cond
      [set (values set #f)]
      [(eq? kind 'heart-rate)
       ;; The estimate is bounded by the highest heart rate in force, so that a
       ;; set one also outweighs what a sensor read falsely.
       (let-values ([(highest estimated?) (%threshold thresholds estimate group 'highest-heart-rate day)])
         (let ([shown (estimate 'shown-heart-rate #f (quarter day))])
           (values (min highest (%greater shown (* least-threshold-share highest))) #t)))]
      [else (values (estimate kind (and (memq kind '(power pace)) group) (quarter day)) #t)])))

(define (%load-by method w settings thresholds estimate)
  (let* ([a (%workout-activity w)] [group (%workout-group w)] [day (%workout-day w)] [s (%workout-summary w)]
         [threshold (lambda (kind) (%threshold thresholds estimate group kind day))])
    (case method
      [(power)
       (let ([watts (%watts a)])
         (and watts
              (let-values ([(value estimated?) (threshold 'power)])
                (and value (values (power-load (%duration a) watts value) value estimated?)))))]
      [(heart-rate)
       (and s (summary-heart-seconds s)
            (let*-values ([(value estimated?) (threshold 'heart-rate)]
                          [(resting r) (threshold 'resting-heart-rate)]
                          [(highest h) (threshold 'highest-heart-rate)])
              (and (> highest resting) (> value resting)
                   (let ([load (heart-load (summary-heart-low s) (summary-heart-seconds s) (inexact resting) (inexact highest)
                                 value (%settings-female? settings))])
                     (and load (values load value estimated?))))))]
      [(pace)
       (let ([rule (hashtable-ref (%settings-paces settings) group #f)] [speed (%figure a 'average-speed)])
         ;; A faster average is of a drive or a fault, and its load absurd.
         (and rule speed (<= speed (%pace-rule-fastest rule))
              (let-values ([(value estimated?) (threshold 'pace)])
                (and value (values (pace-load (%duration a) speed value (%pace-rule-exponent rule)) value estimated?)))))]
      [(effort)
       (and (%workout-effort w)
            (values (effort-load (%session-duration a) (%workout-effort w)) #f #f))])))

(define (%set-load! w settings thresholds estimate)
  (let* ([sport (activities/store:activity-sport (%workout-activity w))]
         [order (cdr (or (assq sport (%settings-methods settings)) (assv #t (%settings-methods settings)) (cons #t %methods)))])
    (let loop ([rest order])
      (when (pair? rest)
        (call-with-values
          (lambda () (%load-by (car rest) w settings thresholds estimate))
          (case-lambda
            [(none) (loop (cdr rest))]
            [(load value estimated?)
             (%workout-load-set! w (inexact load))
             (%workout-method-set! w (car rest))
             (%workout-threshold-set! w value)
             (%workout-estimated-set! w estimated?)]))))))

(define (%better? a b)
  (let ([score (lambda (w)
                 (let ([its (%workout-activity w)] [s (%workout-summary w)])
                   (list (if (%watts its) 1 0) (if (and s (summary-heart-seconds s)) 1 0) (if (%figure its 'distance) 1 0)
                         (%duration its) (- (activities/store:activity-id its)))))])
    (let loop ([x (score a)] [y (score b)])
      (and (pair? x) (or (> (car x) (car y)) (and (= (car x) (car y)) (loop (cdr x) (cdr y))))))))

(define (%mark-doubles! workouts)
  (let* ([n (vector-length workouts)]
         [start (lambda (i) (activities/store:activity-start (%workout-activity (vector-ref workouts i))))]
         [longest (let loop ([i 0] [most 0])
                    (if (= i n)
                        (min most (* 7 24 3600))
                        (loop (+ i 1) (max most (or (%figure (%workout-activity (vector-ref workouts i)) 'elapsed-time) 0)))))]
         [kept (make-vector n #f)])
    (for-each
      (lambda (i)
        (let* ([w (vector-ref workouts i)]
               [a (%workout-activity w)]
               [end (+ (start i) (or (%figure a 'elapsed-time) 0))]
               [doubled (lambda (j)
                          (and (vector-ref kept j)
                               (activities/store:overlap? a (%workout-activity (vector-ref workouts j)))
                               (vector-ref workouts j)))]
               [by (or (let back ([j (- i 1)])
                         (and (>= j 0) (>= (start j) (- (start i) longest))
                              (or (doubled j) (back (- j 1)))))
                       (let on ([j (+ i 1)])
                         (and (< j n) (< (start j) end)
                              (or (doubled j) (on (+ j 1))))))])
          (if by
              (begin
                (%workout-replaced-by-set! w (activities/store:activity-id (%workout-activity by)))
                ;; A recording that arrived after the effort was given has none.
                (unless (%workout-effort by) (%workout-effort-set! by (%workout-effort w))))
              (vector-set! kept i #t))))
      (sort (lambda (i j) (%better? (vector-ref workouts i) (vector-ref workouts j))) (iota n)))))

(define (%effort-key a)
  (cons (activities/store:activity-hash a) (activities/store:activity-place a)))

(define (%work-out activities summaries efforts thresholds settings)
  (let* ([workouts
          (vector-map
            (lambda (a)
              (%make-workout a (%local-day a) (%group settings (activities/store:activity-sport a))
                (%summary-of settings summaries a) #f
                (hashtable-ref efforts (%effort-key a) #f) #f #f #f #f))
            activities)]
         [by-id (make-eqv-hashtable)]
         [by-day (make-eqv-hashtable)])
    (vector-sort!
      (lambda (a b)
        (let ([s (activities/store:activity-start (%workout-activity a))] [t (activities/store:activity-start (%workout-activity b))])
          (or (< s t) (and (= s t) (< (activities/store:activity-id (%workout-activity a)) (activities/store:activity-id (%workout-activity b)))))))
      workouts)
    (%mark-doubles! workouts)
    (let* ([quarters (%quarters workouts)] [estimate (%estimator quarters)])
      (let loop ([i (- (vector-length workouts) 1)] [first #f] [last #f])
        (if (< i 0)
            (%make-snapshot workouts by-id by-day first last quarters estimate thresholds settings)
            (let* ([w (vector-ref workouts i)] [day (%workout-day w)])
              (hashtable-set! by-id (activities/store:activity-id (%workout-activity w)) w)
              (hashtable-update! by-day day (lambda (later) (cons w later)) '())
              ;; Without its samples read, a workout may yet have a better load.
              (when (%workout-summary w) (%set-load! w settings thresholds estimate))
              (loop (- i 1) (if first (min first day) day) (if last (max last day) day))))))))

(define %builder #f)

(define (%build!)
  (%load!)
  (let ([target %wanted] [settings (%current-settings)])
    (%read-activities!)
    (let-values ([(ids read) (hashtable-entries %activities)])
      (let ([summaries (hashtable-copy %summaries)] [efforts (hashtable-copy %efforts)] [thresholds %thresholds])
        (set! %last
          (activities/on-thread:call (lambda () (%work-out read summaries efforts thresholds settings))))
        (set! %made target)))))

(define (%current)
  (let ([asked %wanted])
    (let loop ()
      (if (and %last (>= %made asked))
          %last
          (begin
            (unless (and %builder (not (eq? (task-state %builder) 'done)))
              (set! %builder (spawn-task (lambda (restore) (%build!)))))
            (let-values ([(how detail) (join-task %builder)])
              (unless (eq? how 'returned) (errorf 'training "the training could not be worked out")))
            (loop))))))

;; ---- reading the samples, in the background

;; How many workouts are read between two keepings, and so lost when Tuna
;; stops.
(define %batch 25)

(define (%pending-of snapshot)
  (let loop ([i 0] [out '()])
    (let ([workouts (%snapshot-workouts snapshot)])
      (cond
        [(= i (vector-length workouts)) out]
        [else
         (loop (+ i 1) (if (%workout-summary (vector-ref workouts i)) out (cons (vector-ref workouts i) out)))]))))

(define (%summarize-one settings)
  (lambda (a series)
    (let ([of (lambda (name) (cond [(assq name series) => cdr] [else #f]))]
          [rule (hashtable-ref (%settings-paces settings) (%group settings (activities/store:activity-sport a)) #f)])
      (cons* (activities/store:activity-id a)
             (%summary-key settings a)
             (summarize (of 'time) (of 'stretch) (of 'distance) (of 'heart-rate) (of 'power)
               (and rule (%pace-rule-fastest rule)))))))

(define (%keep-summaries! made)
  (%with-database
    (lambda (db)
      (sqlite-call-with-transaction db
        (lambda ()
          (for-each
            (lambda (m)
              (let ([s (cddr m)])
                (sqlite-execute db "insert or replace into summary values (?, ?, ?, ?, ?, ?, ?, ?)"
                  (car m) (cadr m) (format "~s" (summary-work s)) (summary-heart20 s) (summary-heart-minute s)
                  (format "~s" (summary-reaches s)) (summary-heart-low s) (%doubles (summary-heart-seconds s)))))
            made))
        (sqlite-transaction-mode immediate))))
  (for-each (lambda (m) (hashtable-set! %summaries (car m) (cons (cadr m) (cddr m)))) made))

(define %task #f)
(define %untold? #f)

;; Telling of every batch would draw an open view hundreds of times over a
;; long history.
(define %tell-every 2000)

(define (%now-ms)
  (let ([t (current-time 'time-monotonic)])
    (+ (* 1000 (time-second t)) (div (time-nanosecond t) 1000000))))

(define (%read-samples! settings workouts)
  (let* ([activities (map %workout-activity workouts)]
         [read (lambda (some)
                 (apply activities/store:map-samples (%summarize-one settings) some
                   '(time stretch distance heart-rate power)))]
         [made (guard (c [(not (or (cancelled? c) (warning-only? c))) #f]) (read activities))])
    (%keep-summaries!
      (or made
          ;; One that cannot be read must not keep the rest from being
          ;; read; it is tried again at the next start.
          (filter values
            (map (lambda (a)
                   (guard (c [(not (or (cancelled? c) (warning-only? c)))
                              (report c)
                              (hashtable-set! %summaries (activities/store:activity-id a)
                                (cons (%summary-key settings a)
                                      (make-summary (map (lambda (w) #f) reach-windows) #f #f
                                        (map (lambda (w) #f) reach-windows) #f #f)))
                              #f])
                     (car (read (list a)))))
              activities))))))

(define (%keep-up!)
  (let loop ()
    (let ([snapshot (%current)])
      (when %untold?
        (set! %untold? #f)
        (changed))
      (let ([since (%now-ms)])
        (let read ([rest (%pending-of snapshot)])
          (when (pair? rest)
            (let ([n (min %batch (length rest))])
              (%read-samples! (%snapshot-settings snapshot) (list-head rest n))
              (set! %wanted (+ %wanted 1))
              (if (or %untold? (null? (list-tail rest n)) (>= (- (%now-ms) since) %tell-every))
                  (set! %untold? #t)
                  (read (list-tail rest n))))))))
    (when (or %untold? (not (= %made %wanted)))
      (loop))))

(define (%work!)
  (unless (and %task (not (eq? (task-state %task) 'done)))
    (set! %task (spawn-task (lambda (restore) (%keep-up!))))))

(define (%invalidate!)
  (set! %wanted (+ %wanted 1))
  (set! %untold? #t)
  (%work!))

(define (%activities-changed ids)
  (unless (eq? %changed-ids #t) (set! %changed-ids (append ids %changed-ids)))
  (%invalidate!))

;; ---- what is asked and told

(define (%check-date who text)
  (or (date->day text) (assertion-violation who "not a date as YYYY-MM-DD" text)))

(define (%today-day)
  (let ([d (current-date)]) (civil->day (date-year d) (date-month d) (date-day d))))

(define (today)
  "Returns today's date as YYYY-MM-DD."
  (day->date (%today-day)))

(define (%describe w)
  (let* ([a (%workout-activity w)]
         [figure (lambda (name) (activities/store:figure a name))])
    `((id . ,(activities/store:activity-id a))
      (activity . ,a)
      (date . ,(day->date (%workout-day w)))
      (sport . ,(activities/store:activity-sport a))
      (group . ,(%workout-group w))
      (load . ,(%workout-load w))
      (method . ,(%workout-method w))
      (threshold . ,(%workout-threshold w))
      (estimated . ,(%workout-estimated? w))
      (time . ,(%duration a))
      (distance . ,(figure 'distance))
      (climb . ,(figure 'climb))
      (weighted-power . ,(figure 'weighted-power))
      (effort . ,(%workout-effort w))
      (replaced-by . ,(%workout-replaced-by w))
      (pending . ,(not (%workout-summary w))))))

(define (%workouts-between snapshot from to)
  (if (not (%snapshot-first snapshot))
      '()
      (let ([to (min to (%snapshot-last snapshot))])
        (let loop ([day (max from (%snapshot-first snapshot))] [out '()])
          (if (> day to)
              out
              (loop (+ day 1) (append (reverse (hashtable-ref (%snapshot-by-day snapshot) day '())) out)))))))

(define (workouts . between)
  "Returns every workout, newest first, or, given two dates, YYYY-MM-DD, those from the first to the second, both included, as association lists: id (the activity's, as activities/store:activity takes it), activity (as activities/store:activity gives it), date (local), sport, group, load (100 is an hour at threshold, #f when there is nothing to work it from or it is not worked out yet), method (power, heart-rate, pace, effort or #f), threshold (the one the load was made with: watts, beats a minute or metres a second), estimated (whether that threshold is an estimate), time (seconds, moving where known), distance (metres), climb (metres), weighted-power (watts), effort (1 to 10 or #f), replaced-by (the id of the better recording of this workout, which counts instead of this one, or #f) and pending (its samples are still to be read)."
  (unless (memv (length between) '(0 2)) (assertion-violation 'training/model:workouts "not no date or two" between))
  (let ([from (if (null? between) (least-fixnum) (%check-date 'training/model:workouts (car between)))]
        [to (if (null? between) (greatest-fixnum) (%check-date 'training/model:workouts (cadr between)))])
    (map %describe (%workouts-between (%current) from to))))

(define (latest n)
  "Returns the last N workouts, newest first, as training/model:workouts describes them."
  (unless (and (fixnum? n) (>= n 0)) (assertion-violation 'training/model:latest "not a count" n))
  (let ([workouts (%snapshot-workouts (%current))])
    (let loop ([i (- (vector-length workouts) 1)] [n n] [out '()])
      (if (or (< i 0) (= n 0))
          (reverse out)
          (loop (- i 1) (- n 1) (cons (%describe (vector-ref workouts i)) out))))))

(define (workout id)
  "Returns the workout of the activity ID as training/model:workouts describes one, or #f."
  (unless (fixnum? id) (assertion-violation 'training/model:workout "not an id" id))
  (let ([w (hashtable-ref (%snapshot-by-id (%current)) id #f)])
    (and w (%describe w))))

(define (%counting snapshot from to)
  (remp %workout-replaced-by (%workouts-between snapshot from to)))

(define (%days snapshot from to)
  (let* ([workouts (%snapshot-workouts snapshot)]
         [settings (%snapshot-settings snapshot)]
         [first (if (= 0 (vector-length workouts))
                    from
                    (min from (%workout-day (vector-ref workouts 0))))]
         [loads (make-vector (max 0 (+ 1 (- to first))) 0)])
    (vector-for-each
      (lambda (w)
        (let ([day (%workout-day w)])
          (when (and (%workout-load w) (not (%workout-replaced-by w)) (<= first day to))
            (vector-set! loads (- day first) (+ (vector-ref loads (- day first)) (%workout-load w))))))
      workouts)
    (let ([curve (fitness-and-fatigue loads (%settings-fitness-days settings) (%settings-fatigue-days settings))])
      (map (lambda (i)
             (let ([day (+ from i)])
               (let ([its (vector-ref curve (- day first))])
                 `((date . ,(day->date day))
                   (load . ,(inexact (vector-ref loads (- day first))))
                   (fitness . ,(car its))
                   (fatigue . ,(cdr its))
                   (form . ,(- (car its) (cdr its)))))))
        (iota (max 0 (+ 1 (- to from))))))))

(define (days from to)
  "Returns each day from the date FROM to the date TO, both YYYY-MM-DD and included, as association lists: date, load (of the workouts that count, 0 on a rest day), fitness and fatigue (exponential means of daily load over training/model:fitness-days and fatigue-days, from nothing before the first workout) and form (fitness less fatigue of the same day)."
  (let ([from (%check-date 'training/model:days from)] [to (%check-date 'training/model:days to)])
    (%days (%current) from to)))

(define (%week-total workouts)
  (let ([sum (lambda (f) (fold-left (lambda (total w) (+ total (or (f w) 0))) 0 workouts))])
    `((count . ,(length workouts))
      (time . ,(sum (lambda (w) (%duration (%workout-activity w)))))
      (distance . ,(sum (lambda (w) (activities/store:figure (%workout-activity w) 'distance))))
      (climb . ,(sum (lambda (w) (activities/store:figure (%workout-activity w) 'climb))))
      (load . ,(sum %workout-load))
      (without-load . ,(length (remp %workout-load workouts))))))

(define (%week-of snapshot day)
  (week-start day (%settings-first-day (%snapshot-settings snapshot))))

(define (%sports workouts)
  (fold-left (lambda (out w)
               (let ([sport (activities/store:activity-sport (%workout-activity w))])
                 (if (memq sport out) out (append out (list sport)))))
    '() workouts))

(define (%of-sport sport workouts)
  (filter (lambda (w) (eq? sport (activities/store:activity-sport (%workout-activity w)))) workouts))

(define (weeks n)
  "Returns the last N weeks, this one first, as association lists: start (the date of its first day, per training/model:first-day-of-week), sports (an association list from a sport to its totals) and total. Totals are of the workouts that count: count, time (seconds), distance and climb (metres), load, and without-load, how many of them have no load and are not in it."
  (unless (and (fixnum? n) (> n 0)) (assertion-violation 'training/model:weeks "not a positive count" n))
  (let* ([snapshot (%current)]
         [this (%week-of snapshot (%today-day))])
    (map (lambda (i)
           (let* ([start (- this (* 7 i))]
                  [its (%counting snapshot start (+ start 6))])
             `((start . ,(day->date start))
               (sports . ,(map (lambda (sport) (cons sport (%week-total (%of-sport sport its)))) (%sports its)))
               (total . ,(%week-total its)))))
      (iota n))))

(define (%load-total workouts)
  (inexact (fold-left (lambda (total w) (+ total (or (%workout-load w) 0))) 0 workouts)))

(define (loads from to by)
  "Returns the load from the date FROM to the date TO, both YYYY-MM-DD and included, oldest first, for each day when BY is day, or for each week that holds one of them when BY is week (weeks as training/model:weeks starts them), as association lists: start (the date of the day, or of the week's first day), load and sports (an association list from a sport to its load, those with a load only). Only workouts that count are summed, and of a week only its days from FROM to TO."
  (unless (memq by '(day week)) (assertion-violation 'training/model:loads "neither day nor week" by))
  (let* ([from (%check-date 'training/model:loads from)] [to (%check-date 'training/model:loads to)]
         [snapshot (%current)] [step (if (eq? by 'day) 1 7)])
    (let loop ([start (if (eq? by 'day) from (%week-of snapshot from))] [out '()])
      (if (> start to)
          (reverse out)
          (let ([its (%counting snapshot (max from start) (min to (+ start step -1)))])
            (loop (+ start step)
              (cons `((start . ,(day->date start))
                      (load . ,(%load-total its))
                      (sports . ,(filter (lambda (entry) (> (cdr entry) 0))
                                   (map (lambda (sport) (cons sport (%load-total (%of-sport sport its)))) (%sports its)))))
                out)))))))

(define (methods-used . between)
  "Returns how many workouts that count have their load from each method, as an association list from power, heart-rate, pace, effort and none (no load) to a count, over the dates from the first of BETWEEN to the second, YYYY-MM-DD, or over the year up to today. Workouts whose samples are still to be read are left out."
  (unless (memv (length between) '(0 2)) (assertion-violation 'training/model:methods-used "not no date or two" between))
  (let* ([to (if (null? between) (%today-day) (%check-date 'training/model:methods-used (cadr between)))]
         [from (if (null? between) (- to 364) (%check-date 'training/model:methods-used (car between)))]
         [its (filter %workout-summary (%counting (%current) from to))])
    (map (lambda (method)
           (cons method (length (filter (lambda (w) (eq? (or (%workout-method w) 'none) method)) its))))
      (append %methods '(none)))))

(define (%any? proc snapshot)
  (let ([workouts (%snapshot-workouts snapshot)])
    (let loop ([i 0])
      (and (< i (vector-length workouts))
           (or (proc (vector-ref workouts i)) (loop (+ i 1)))))))

(define (%groups snapshot)
  (let ([seen (make-eq-hashtable)])
    (vector-for-each (lambda (w) (hashtable-set! seen (%workout-group w) #t)) (%snapshot-workouts snapshot))
    (for-each (lambda (t) (unless (eq? (car t) 'any) (hashtable-set! seen (car t) #t))) (%snapshot-thresholds snapshot))
    (sort (lambda (a b) (string<? (symbol->string a) (symbol->string b))) (vector->list (hashtable-keys seen)))))

(define (%has-data? snapshot group kind)
  (let ([settings (%snapshot-settings snapshot)])
    (%any? (lambda (w)
             (and (eq? group (%workout-group w))
                  (case kind
                    [(power) (and (%watts (%workout-activity w)) #t)]
                    [(pace) (and (hashtable-ref (%settings-paces settings) group #f) (%figure (%workout-activity w) 'average-speed) #t)]
                    [else #t])))
      snapshot)))

(define (first-date)
  "Returns the date of the oldest workout, YYYY-MM-DD, or #f."
  (let ([first (%snapshot-first (%current))]) (and first (day->date first))))

(define (threshold-kinds)
  "Returns, for each group of sports that has workouts or a set threshold, the kinds of threshold that can make a load of its workouts, as an association list from a group to a list of power, pace and heart-rate. A resting and a highest heart rate, and a heart rate for all sports, are of the group any, which is not listed."
  (let ([snapshot (%current)])
    (map (lambda (group)
           (cons group
             (append
               (if (or (memq group '(cycling running rowing)) (%has-data? snapshot group 'power)) '(power) '())
               (if (tables:ref pace-rules group) '(pace) '())
               '(heart-rate))))
      (%groups snapshot))))

(define (%in-force snapshot group kind day)
  (%threshold (%snapshot-thresholds snapshot) (%snapshot-estimates snapshot) group kind day))

;; Only kinds that the group's workouts or settings give a use are listed.
(define (%thresholds-on snapshot day)
  (define row (lambda (group kind)
               (let-values ([(value estimated?) (%in-force snapshot group kind day)])
                 (and value
                      (let ([from (and (not estimated?)
                                       (fold-left
                                         (lambda (from t)
                                           (if (and (eq? (cadr t) kind) (<= (caddr t) day) (= (cadddr t) value)
                                                    (memq (car t) (list group 'any)))
                                               (max (or from (caddr t)) (caddr t))
                                               from))
                                         #f (%snapshot-thresholds snapshot)))])
                        (list group kind value from estimated?))))))
    (define heart?
      (%any? (lambda (w) (let ([s (%workout-summary w)]) (and s (summary-heart-seconds s) #t))) snapshot))
    (define (heart-row kind)
      (and (or heart? (%set-value (%snapshot-thresholds snapshot) 'any kind day)) (row 'any kind)))
    (filter values
      (append
        (list (heart-row 'resting-heart-rate) (heart-row 'highest-heart-rate) (heart-row 'heart-rate))
        (apply append
          (map (lambda (group)
                 (list (and (or (%set-value (%snapshot-thresholds snapshot) group 'power day) (%has-data? snapshot group 'power))
                            (row group 'power))
                       (and (%set-value (%snapshot-thresholds snapshot) group 'heart-rate day) (row group 'heart-rate))
                       (and (or (%set-value (%snapshot-thresholds snapshot) group 'pace day) (%has-data? snapshot group 'pace))
                            (row group 'pace))))
            (%groups snapshot))))))

(define (%describe-threshold row)
  `((group . ,(car row)) (kind . ,(cadr row)) (value . ,(caddr row))
    (from . ,(and (cadddr row) (day->date (cadddr row))))
    (estimated . ,(car (cddddr row)))))

(define (thresholds . date)
  "Returns the thresholds in force on DATE, YYYY-MM-DD, today if not given, as association lists: group (a sport's group, or any for all sports), kind (power in watts, heart-rate in beats a minute, pace as a speed in metres a second, resting-heart-rate, highest-heart-rate), value, from (the date it was set from, #f for an estimate) and estimated (worked out from the workouts of the year before, not set)."
  (unless (<= (length date) 1) (assertion-violation 'training/model:thresholds "more than a date" date))
  (let ([day (if (null? date) (%today-day) (%check-date 'training/model:thresholds (car date)))])
    (map %describe-threshold (%thresholds-on (%current) day))))

(define (set-thresholds)
  "Returns every threshold that was set, as association lists of group, kind, from and value."
  (%load!)
  (map (lambda (t) `((group . ,(car t)) (kind . ,(cadr t)) (from . ,(day->date (caddr t))) (value . ,(cadddr t))))
    (sort (lambda (a b)
            (let ([x (format "~a ~a" (car a) (cadr a))] [y (format "~a ~a" (car b) (cadr b))])
              (or (string<? x y) (and (string=? x y) (< (caddr a) (caddr b))))))
      %thresholds)))

;; A difference within this of the set value is noise.
(define %better-by 1.02)

(define (suggestions)
  "Returns the estimates that are over 2% above the threshold set and in force today, as association lists of group, kind, value (the set one) and estimate. Nothing is changed by them."
  (let* ([snapshot (%current)] [day (%today-day)])
    (filter values
      (map (lambda (row)
             (and (not (car (cddddr row)))
                  (memq (cadr row) '(power heart-rate pace))
                  (let* ([group (car row)] [kind (cadr row)]
                         [estimate ((%snapshot-estimates snapshot) (if (eq? kind 'heart-rate) 'shown-heart-rate kind)
                                     (and (memq kind '(power pace)) group) (quarter day))])
                    (and estimate
                         (let-values ([(highest estimated?) (%in-force snapshot 'any 'highest-heart-rate day)])
                           (let ([estimate (if (eq? kind 'heart-rate) (min estimate highest) estimate)])
                             (and (> estimate (* (caddr row) %better-by))
                                  `((group . ,group) (kind . ,kind) (value . ,(caddr row)) (estimate . ,estimate)))))))))
        (%thresholds-on snapshot day)))))

(define (pending)
  "Returns how many workouts' samples are still to be read, whose loads are not yet worked out."
  (length (%pending-of (%current))))

(define (%check-threshold who group kind)
  (unless (symbol? group) (assertion-violation who "not a group of sports or any" group))
  (unless (memq kind %kinds) (assertion-violation who "not power, heart-rate, pace, resting-heart-rate or highest-heart-rate" kind))
  (when (and (memq kind '(resting-heart-rate highest-heart-rate)) (not (eq? group 'any)))
    (assertion-violation who "a resting or highest heart rate is of the group any" group))
  (when (and (memq kind '(power pace)) (eq? group 'any))
    (assertion-violation who "power and pace are set for a group of sports" kind)))

(define (%without group kind day)
  (remp (lambda (t) (and (eq? (car t) group) (eq? (cadr t) kind) (= (caddr t) day))) %thresholds))

(define (%with-threshold thresholds group kind day value)
  (cons (list group kind day value)
    (remp (lambda (t) (and (eq? (car t) group) (eq? (cadr t) kind) (= (caddr t) day))) thresholds)))

(define (%copy w)
  (%make-workout (%workout-activity w) (%workout-day w) (%workout-group w) (%workout-summary w)
    (%workout-replaced-by w) (%workout-effort w) #f #f #f #f))

(define (threshold-changes group kind value from)
  "Returns how many workouts that count would get another load, or a load or none where they have not, if training/model:set-threshold! were called with the same arguments. Nothing is changed."
  (%check-threshold 'training/model:threshold-changes group kind)
  (unless (and (real? value) (> value 0)) (assertion-violation 'training/model:threshold-changes "not a positive number" value))
  (let* ([day (%check-date 'training/model:threshold-changes from)]
         [snapshot (%current)]
         [thresholds (%with-threshold (%snapshot-thresholds snapshot) group kind day (inexact value))])
    (activities/on-thread:call
      (lambda ()
        ;; The snapshot's own estimator keeps what it made, for one thread.
        (let ([estimate (%estimator (%snapshot-quarters snapshot))] [settings (%snapshot-settings snapshot)])
          (fold-left
            (lambda (n w)
              (if (and (%workout-summary w) (or (eq? group 'any) (eq? group (%workout-group w))))
                  (let ([after (%copy w)])
                    (%set-load! after settings thresholds estimate)
                    (if (equal? (%workout-load after) (%workout-load w)) n (+ n 1)))
                  n))
            0
            (%counting snapshot day (greatest-fixnum))))))))

(define (set-threshold! group kind value from)
  "Sets the threshold of KIND for GROUP (a sport's group, as training/model:sport-group gives, or any) from the date FROM, YYYY-MM-DD, on: power in watts, heart-rate in beats a minute, pace as a speed in metres a second, and, for the group any, resting-heart-rate and highest-heart-rate."
  (%check-threshold 'training/model:set-threshold! group kind)
  (unless (and (real? value) (> value 0)) (assertion-violation 'training/model:set-threshold! "not a positive number" value))
  (let ([day (%check-date 'training/model:set-threshold! from)] [value (inexact value)])
    (%load!)
    (%with-database
      (lambda (db)
        (sqlite-execute db "insert or replace into threshold values (?, ?, ?, ?)"
          (symbol->string group) (symbol->string kind) day value)))
    (set! %thresholds (%with-threshold %thresholds group kind day value))
    (%invalidate!)))

(define (remove-threshold! group kind from)
  "Removes the threshold of KIND for GROUP set from the date FROM."
  (%check-threshold 'training/model:remove-threshold! group kind)
  (let ([day (%check-date 'training/model:remove-threshold! from)])
    (%load!)
    (%with-database
      (lambda (db)
        (sqlite-execute db "delete from threshold where sport_group = ? and kind = ? and day = ?"
          (symbol->string group) (symbol->string kind) day)))
    (set! %thresholds (%without group kind day))
    (%invalidate!)))

(define (%effort-keys a)
  (let* ([snapshot (%current)]
         [id (activities/store:activity-id a)]
         [w (hashtable-ref (%snapshot-by-id snapshot) id #f)]
         [counting (or (and w (%workout-replaced-by w)) id)]
         [of-the-workout? (lambda (w)
                            (or (eqv? counting (activities/store:activity-id (%workout-activity w)))
                                (eqv? counting (%workout-replaced-by w))))])
    (cons (%effort-key a)
      (map (lambda (w) (%effort-key (%workout-activity w)))
        (filter of-the-workout? (vector->list (%snapshot-workouts snapshot)))))))

(define (set-effort! id effort)
  "Says how hard the workout of the activity ID felt, from 1, very easy, to 10, all out, or takes it back with #f. It holds for every recording of the workout."
  (unless (fixnum? id) (assertion-violation 'training/model:set-effort! "not an id" id))
  (unless (or (not effort) (and (fixnum? effort) (<= 1 effort 10)))
    (assertion-violation 'training/model:set-effort! "not from 1 to 10 or #f" effort))
  (let ([a (activities/store:activity id)])
    (unless a (assertion-violation 'training/model:set-effort! "no activity of this id" id))
    (let ([keys (%effort-keys a)])
      (%load!)
      (%with-database
        (lambda (db)
          (sqlite-call-with-transaction db
            (lambda ()
              (for-each
                (lambda (key)
                  (if effort
                      (sqlite-execute db "insert or replace into effort values (?, ?, ?)" (car key) (cdr key) effort)
                      (sqlite-execute db "delete from effort where original = ? and place = ?" (car key) (cdr key))))
                keys))
            (sqlite-transaction-mode immediate))))
      (for-each
        (lambda (key) (if effort (hashtable-set! %efforts key effort) (hashtable-delete! %efforts key)))
        keys)
      (%invalidate!))))

(for-each
  (lambda (entry) (for-each (lambda (sport) (tables:set! sport-groups sport (car entry))) (cdr entry)))
  '((running running trail-running track-running treadmill-running)
    (cycling cycling mountain-biking gravel-cycling indoor-cycling virtual-cycling)
    (walking walking hiking)
    (swimming pool-swimming open-water-swimming)
    (rowing rowing indoor-rowing)))

(tables:set! pace-rules 'running (%make-pace-rule 2 7.0))
(tables:set! pace-rules 'swimming (%make-pace-rule 3 2.5))

(hooks:add! activities/store:changed %activities-changed)
(%work!)
