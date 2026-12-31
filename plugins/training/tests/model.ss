#!tuna
(import (tuna) (test) (test-runner) (tables) (hooks) (activities store) (training model) (training figures)
        (plugins) (sqlite))

(tables:set! activities/store:formats "lst"
  (activities/store:file-format (lambda (bytes) (read (open-input-string (utf8->string bytes)))) 1))

(define today (date->day (training/model:today)))

(define (date ago) (day->date (- today ago)))

(define %files 0)

(define (record! sport ago hour seconds . measured)
  (set! %files (+ %files 1))
  (let ([path (format "~a/~a.lst" (getenv "HOME") %files)]
        [series (lambda (entry)
                  (cons (car entry)
                        (list->vector
                          (map (lambda (t)
                                 (cond
                                   [(procedure? (cdr entry)) ((cdr entry) t)]
                                   [(eq? (car entry) 'distance) (* (cdr entry) t)]
                                   [else (cdr entry)]))
                            (iota (+ seconds 1))))))])
    (call-with-output-file path
      (lambda (p)
        (write `(((sport . ,sport) (start . ,(+ (* 86400 (- today ago)) (* 3600 hour) %files)) (zone . "+00:00")
                  (series (time . ,(list->vector (iota (+ seconds 1)))) ,@(map series measured))))
          p))
      'replace)
    (activities/store:activity-id (car (activities/store:outcome-activities (activities/store:import-file! path))))))

(define (read-all!) (test-runner:wait-until (lambda () (= 0 (training/model:pending)))))

(define (of id key) (cdr (assq key (training/model:workout id))))

(define (near? expected got) (< (abs (- expected got)) (max 0.01 (* 0.005 (abs expected)))))

(define-syntax check-near
  (syntax-rules ()
    [(_ expected got) (let ([v got]) (if (and v (near? expected v)) (check #t) (check-equal? expected v)))]))

(define changes 0)
(hooks:add! training/model:changed (lambda () (set! changes (+ changes 1))))

(define (after-change thunk)
  (let ([before changes])
    (thunk)
    (test-runner:wait-until (lambda () (> changes before)))))

(define ride #f)
(define run-with-heart #f)
(define run-by-pace #f)
(define strength #f)

(test "with nothing set each workout's load says what made it"
  (set! ride (record! 'cycling 3 10 3600 '(distance . 8) '(power . 200)))
  (set! run-with-heart (record! 'running 2 10 2400 '(distance . 3) '(heart-rate . 150)))
  (set! run-by-pace (record! 'running 1 10 1800 '(distance . 3)))
  (set! strength (record! 'strength 1 15 3600))
  (read-all!)
  (check-equal? '(power heart-rate pace #f) (map (lambda (id) (of id 'method)) (list ride run-with-heart run-by-pace strength)))
  (check-equal? '(#t #t #t) (map (lambda (id) (of id 'estimated)) (list ride run-with-heart run-by-pace)))
  (check-near 190. (of ride 'threshold))
  (check-near (* 100 (expt (/ 200. 190) 2)) (of ride 'load))
  (check-near 147. (of run-with-heart 'threshold))
  (check-near 3. (of run-by-pace 'threshold))
  (check-near 50. (of run-by-pace 'load))
  (check-equal? #f (of strength 'load)))

(test "an effort gives a workout with nothing else a load, and tells of it"
  (after-change (lambda () (training/model:set-effort! strength 6)))
  (check-equal? 'effort (of strength 'method))
  (check-near 70. (of strength 'load))
  (after-change (lambda () (training/model:set-effort! strength #f)))
  (check-equal? #f (of strength 'load))
  (after-change (lambda () (training/model:set-effort! strength 6))))

(test "a threshold set from a date changes loads from it on and no earlier ones"
  (let* ([earlier (record! 'cycling 40 10 3600 '(distance . 8) '(power . 200))]
         [later (record! 'cycling 10 10 3600 '(distance . 8) '(power . 200))])
    (read-all!)
    (let ([before (of earlier 'load)])
      (after-change (lambda () (training/model:set-threshold! 'cycling 'power 250 (date 20))))
      (check-near before (of earlier 'load))
      (check-near 64. (of later 'load))
      (check-near 64. (of ride 'load))
      (check-equal? #f (of later 'estimated))
      (check-equal? `((cycling power ,(date 20) 250.))
        (map (lambda (t) (map cdr t)) (training/model:set-thresholds)))
      (after-change (lambda () (training/model:remove-threshold! 'cycling 'power (date 20))))
      (check-near before (of later 'load)))))

(test "a better estimate after a set threshold is only suggested"
  (training/model:set-threshold! 'cycling 'power 150 (date 20))
  (let ([s (find (lambda (s) (eq? 'power (cdr (assq 'kind s)))) (training/model:suggestions))])
    (check-near 190. (cdr (assq 'estimate s)))
    (check-near 150. (cdr (assq 'value s))))
  (check-near (* 100 (expt (/ 200. 150) 2)) (of ride 'load))
  (training/model:remove-threshold! 'cycling 'power (date 20)))

(define (activity id) (activities/store:activity id))

(define (other-recording id)
  (find (lambda (r) (not (= r id))) (activities/store:activity-recording-ids (activity id))))

(define (on-day ago) (cdr (assq 'load (car (training/model:days (date ago) (date ago))))))

(test "a workout of several recordings counts once, by its main one, and by another once that is chosen"
  (let ([first (record! 'running 5 10 1800 '(distance . 3))])
    (check-equal? first (record! 'running 5 10 1790 '(distance . 3) '(heart-rate . 150)))
    (read-all!)
    (check-equal? 'heart-rate (of first 'method))
    (check-near (of first 'load) (on-day 5))
    (let ([before (of first 'load)])
      (let ([key (activities/store:activity-samples-key (activity first))])
        (activities/store:choose-main! (activity first) first)
        (check (not (string=? key (activities/store:activity-samples-key (activity first))))))
      (read-all!)
      (check-equal? 'heart-rate (of first 'method))
      (check-near before (of first 'load)))
    (activities/store:delete! (activity first))
    ;; The reading just done may still be about to tell of itself, so a
    ;; change is not yet a sign of the deletion.
    (test-runner:wait-until (lambda () (not (training/model:workout first))))
    (check-equal? 0. (on-day 5))))

(test "an effort is of the workout, through a split and a join of its recordings"
  (let ([first (record! 'strength 6 10 1800)])
    (record! 'strength 6 10 1800)
    (read-all!)
    (after-change (lambda () (training/model:set-effort! first 6)))
    (let ([new #f])
      (set! new (activities/store:split! (activity first) (other-recording first)))
      (test-runner:wait-until (lambda () (training/model:workout new)))
      (read-all!)
      (check-equal? '(6 #f) (list (of first 'effort) (of new 'effort)))
      (after-change (lambda () (training/model:set-effort! first #f)))
      (after-change (lambda () (training/model:set-effort! new 3)))
      (activities/store:join! (activity first) (activity new))
      (test-runner:wait-until (lambda () (not (training/model:workout new))))
      (check-equal? 3 (of first 'effort))
      (let ([again #f])
        (set! again (activities/store:split! (activity first) (other-recording first)))
        (test-runner:wait-until (lambda () (training/model:workout again)))
        (read-all!)
        (check-equal? '(3 #f) (list (of first 'effort) (of again 'effort)))
        (after-change (lambda () (activities/store:delete! (activity again))))))
    (after-change (lambda () (activities/store:delete! (activity first))))))

(test "a week's totals are the sum of its workouts"
  (let* ([weeks (training/model:weeks 10)]
         [counted (training/model:workouts)]
         [sum (lambda (key items) (fold-left (lambda (n x) (+ n (or (cdr (assq key x)) 0))) 0 items))]
         [totals (map (lambda (w) (cdr (assq 'total w))) weeks)])
    (check-equal? (length counted) (sum 'count totals))
    (check-near (sum 'time counted) (sum 'time totals))
    (check-near (sum 'distance counted) (sum 'distance totals))
    (check-near (sum 'load counted) (sum 'load totals))
    (for-each
      (lambda (week)
        (let ([sports (map cdr (cdr (assq 'sports week)))] [total (cdr (assq 'total week))])
          (check-equal? (cdr (assq 'count total)) (sum 'count sports))
          (check-near (cdr (assq 'load total)) (sum 'load sports))))
      weeks)))

(test "fitness and fatigue are exponential means of daily load, and form their difference"
  (let ([first (car (training/model:days (date 40) (date 40)))]
        [load (of (cdr (assq 'id (car (reverse (training/model:workouts))))) 'load)])
    (check-near (* load (- 1 (exp (/ -1 42)))) (cdr (assq 'fitness first)))
    (check-near (* load (- 1 (exp (/ -1 7)))) (cdr (assq 'fatigue first)))
    (check-near (- (cdr (assq 'fitness first)) (cdr (assq 'fatigue first))) (cdr (assq 'form first)))))

(test "fitness and fatigue agree with GoldenCheetah's"
  (let* ([loads (list->vector
                  (append '(60 80 0 100 60 150 0 66 88 0 110 66 165 0 72 96 0 120 72 180 0 36 48 0 60 36 90 0 60 80 0 100 60 150 0 66 88 0 110 66 165 0)
                    (make-list 56 0)))]
         [curve (fitness-and-fatigue loads 42 7)])
    (check-near 1.4117 (car (vector-ref curve 0)))
    (check-near 7.9873 (cdr (vector-ref curve 0)))
    (check-near 9.8777 (car (vector-ref curve 6)))
    (check-near 40.5876 (cdr (vector-ref curve 6)))
    (check-near 29.7367 (car (vector-ref curve 27)))
    (check-near 50.3331 (cdr (vector-ref curve 27)))))

(test "a load from heart rate is Banister's TRIMP against an hour at threshold"
  (for-each
    (lambda (seconds beats resting highest threshold load)
      (check-near load (heart-load beats (flvector (inexact seconds)) resting highest threshold #f)))
    '(3600 5400 1800) '(150 135 172) '(50. 45. 55.) '(190. 185. 195.) '(170. 165. 175.) '(63.3429 74.5541 46.785)))

(test "weighted power and its load agree with sweatpy's"
  (let* ([steps (append (map (lambda (t) (+ 100 (* 100 (/ t 119)))) (iota 120))
                  (apply append (map (lambda (s) (make-list (cadr s) (car s)))
                                  '((400 30) (100 30) (400 30) (100 30) (400 30) (100 30) (400 30) (100 30) (400 30) (100 30)
                                    (400 30) (100 30) (250 300) (0 60) (180 180) (320 120) (150 60)))))]
         [watts (list->vector steps)]
         [id (record! 'indoor-cycling 7 10 1199 (cons 'power (lambda (t) (inexact (vector-ref watts t)))))])
    (training/model:set-threshold! 'cycling 'power 250 (date 8))
    (read-all!)
    (check-near 255.1946 (of id 'weighted-power))
    (check-near 34.73 (of id 'load))
    (training/model:remove-threshold! 'cycling 'power (date 8))))

(test "the threshold changes told of before saving are those saving makes"
  (let* ([loads (lambda () (map (lambda (w) (cons (cdr (assq 'id w)) (cdr (assq 'load w)))) (training/model:workouts)))]
         [before (loads)]
         [told (training/model:threshold-changes 'cycling 'power 250 (date 20))])
    (check-equal? before (loads))
    (after-change (lambda () (training/model:set-threshold! 'cycling 'power 250 (date 20))))
    (check-equal? told (length (filter (lambda (now) (not (equal? (cdr now) (cdr (assv (car now) before))))) (loads))))
    (check (> told 0))
    (check-equal? 0 (training/model:threshold-changes 'cycling 'power 250 (date 20)))
    (after-change (lambda () (training/model:remove-threshold! 'cycling 'power (date 20))))))

(test "load by day and by week adds up what counts, by sport"
  (let* ([from (date 40)] [to (date 0)]
         [days (training/model:loads from to 'day)]
         [weeks (training/model:loads from to 'week)]
         [sum (lambda (periods) (fold-left (lambda (n p) (+ n (cdr (assq 'load p)))) 0 periods))]
         [counted (training/model:workouts from to)])
    (check-equal? 41 (length days))
    (check-near (fold-left (lambda (n w) (+ n (or (cdr (assq 'load w)) 0))) 0 counted) (sum days))
    (check-near (sum days) (sum weeks))
    (for-each (lambda (p) (check-near (cdr (assq 'load p)) (fold-left (lambda (n s) (+ n (cdr s))) 0 (cdr (assq 'sports p)))))
      weeks)))

(test "the workouts of a year are counted by the method of their load"
  (let ([its (training/model:workouts (date 364) (date 0))]
        [used (training/model:methods-used)])
    (check-equal? '(power heart-rate pace effort none) (map car used))
    (for-each (lambda (entry)
                (check-equal? (length (filter (lambda (w) (eq? (or (cdr (assq 'method w)) 'none) (car entry))) its)) (cdr entry)))
      used)))

(define (work . watts) (map (lambda (w s) (and w (* w s))) watts reach-windows))

(test "power is estimated from hard efforts of 3 to 20 minutes, never past 95% of the longest of them"
  (check-near 190. (estimate-power (work 200. 200. 200. 200.)))
  (check-near 247. (estimate-power (work 260. 260. #f #f)))
  (check-near 220. (estimate-power (work 300. 260. #f #f)))
  (check-near 247. (estimate-power (work 260. 260. 200. 150.)))
  (check-equal? #f (estimate-power (work 300. #f #f #f))))

(test "an effort is of one workout of its file, kept by the file's hash and the workout's place"
  (let ([path (format "~a/two.lst" (getenv "HOME"))])
    (call-with-output-file path
      (lambda (p)
        (write (map (lambda (start)
                      `((sport . strength) (start . ,(+ (* 86400 (- today 9)) start)) (zone . "+00:00")
                        (series (time . ,(list->vector (iota 601))))))
                 '(3600 36000))
          p))
      'replace)
    (let* ([two (activities/store:outcome-activities (activities/store:import-file! path))]
           [first (car (sort (lambda (a b) (< (activities/store:activity-start a) (activities/store:activity-start b))) two))]
           [second (car (remq first two))])
      (read-all!)
      (after-change (lambda () (training/model:set-effort! (activities/store:activity-id second) 4)))
      (check-equal? '(#f 4) (list (of (activities/store:activity-id first) 'effort) (of (activities/store:activity-id second) 'effort)))
      (let ([db (sqlite-open (string-append (plugins:data-folder) "/training/training.sqlite") (sqlite-open-options read-only))])
        (check-equal? (vector (activities/store:activity-hash second) (activities/store:activity-place second) 4)
          (sqlite-row db "select original, place, effort from effort where effort = 4"))
        (sqlite-close db)))))

(test "an effort is of every recording of its workout"
  (let ([first (record! 'strength 11 10 1800)])
    (read-all!)
    (after-change (lambda () (training/model:set-effort! first 7)))
    (let* ([second (record! 'strength 11 10 1790 '(distance . 1))]
           [efforts (lambda () (list (of first 'effort) (of second 'effort)))])
      (read-all!)
      (check-equal? second (of first 'replaced-by))
      (check-equal? '(7 7) (efforts))
      (after-change (lambda () (training/model:set-effort! second #f)))
      (check-equal? '(#f #f) (efforts))
      (after-change (lambda () (training/model:set-effort! first 3)))
      (check-equal? '(3 3) (efforts))
      (let ([db (sqlite-open (string-append (plugins:data-folder) "/training/training.sqlite") (sqlite-open-options read-only))])
        (check-equal? (vector 2) (sqlite-row db "select count(*) from effort where effort = 3"))
        (sqlite-close db)))))

(define (reaches-at-3 seconds fast?)
  (let ([time (make-flvector (+ seconds 1) 0.0)] [distance (make-flvector (+ seconds 1) 0.0)])
    (do ([t 1 (+ t 1)]) ((> t seconds))
      (flvector-set! time t (inexact t))
      (flvector-set! distance t (+ (flvector-ref distance (- t 1)) (if (fast? t) 15. 3.))))
    (summary-reaches (summarize time #f distance #f #f 7))))

(test "single steps faster than anyone runs leave the best efforts nearly as they were"
  (for-each (lambda (clean got) (check-near clean got))
    (reaches-at-3 2400 (lambda (t) #f))
    (reaches-at-3 2400 (lambda (t) (= 0 (mod t 300))))))

(test "no best effort reaches across 10 s faster than anyone runs"
  ;; The window spans the 9 fast steps, which add no distance.
  (check-near 3573. (list-ref (reaches-at-3 1800 (lambda (t) (< 900 t 910))) 3))
  (let ([driven (reaches-at-3 1800 (lambda (t) (< 900 t 911)))])
    (check-near 2160. (list-ref driven 2))
    (check-equal? #f (list-ref driven 3))))

(test "a drive at the end of a run changes no threshold pace and gets no load from pace"
  (let ([drive (record! 'running 12 10 2400
                 (cons 'distance (lambda (t) (if (<= t 1200) (* 3 t) (+ 3600 (* 15 (- t 1200)))))))])
    (read-all!)
    (check-near 3. (of run-by-pace 'threshold))
    (check-near 50. (of run-by-pace 'load))
    (check-equal? #f (of drive 'method))
    (check-equal? #f (of drive 'load))))

(define (falsely-read! ago beats seconds)
  (record! 'running ago 10 2400 '(distance . 3)
    (cons 'heart-rate (lambda (t) (if (< 600 t (+ 601 seconds)) beats 140)))))

(test "a heart rate read high for some seconds changes no threshold, and a set highest one bounds the estimate"
  (let ([load (of run-with-heart 'load)])
    (falsely-read! 4 221 15)
    (read-all!)
    (check-near 147. (of run-with-heart 'threshold))
    (check-near load (of run-with-heart 'load)))
  (let ([long (falsely-read! 6 230 90)])
    (read-all!)
    (check-near 176. (of run-with-heart 'threshold))
    (let* ([loads (lambda () (map (lambda (w) (cons (cdr (assq 'id w)) (cdr (assq 'load w)))) (training/model:workouts)))]
           [before (loads)]
           [told (training/model:threshold-changes 'any 'highest-heart-rate 185 (date 3))])
      (after-change (lambda () (training/model:set-threshold! 'any 'highest-heart-rate 185 (date 3))))
      (check-equal? told (length (filter (lambda (now) (not (equal? (cdr now) (cdr (assv (car now) before))))) (loads))))
      (check (> told 0))
      (check-near 148. (of run-with-heart 'threshold))
      (check-near 176. (of long 'threshold))
      (after-change (lambda () (training/model:set-threshold! 'any 'highest-heart-rate 140 (date 3))))
      (check-near 140. (of run-with-heart 'threshold))
      (after-change (lambda () (training/model:set-threshold! 'any 'heart-rate 120 (date 3))))
      (let ([s (find (lambda (s) (eq? 'heart-rate (cdr (assq 'kind s)))) (training/model:suggestions))])
        (check-near 140. (cdr (assq 'estimate s))))
      (after-change (lambda () (training/model:remove-threshold! 'any 'heart-rate (date 3))))
      (after-change (lambda () (training/model:remove-threshold! 'any 'highest-heart-rate (date 3)))))))

(test "what cannot be set is refused"
  (check-raises assertion-violation? (training/model:set-threshold! 'any 'power 200 (date 0)))
  (check-raises assertion-violation? (training/model:set-threshold! 'running 'resting-heart-rate 50 (date 0)))
  (check-raises assertion-violation? (training/model:set-threshold! 'cycling 'power 200 "2025-02-30"))
  (check-raises assertion-violation? (training/model:set-effort! strength 11)))
