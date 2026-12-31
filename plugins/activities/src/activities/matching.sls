;; Which recordings are of one workout, which of them it is judged by, and
;; where another's samples fall on that one's clock. Nothing here depends on
;; the order recordings came in, except where two differ in nothing else.
(library (activities matching)
  (export make-candidate candidate? candidate-id candidate-sport candidate-start candidate-length candidate-original
          candidate-place candidate-format candidate-device candidate-fixed candidate-chosen candidate-series
          candidate-series-set!
          longest matches? group number main-order main-of line-up)
  (import (chezscheme))

  ;; START and LENGTH are in milliseconds. FIXED is the number of the workout
  ;; the user put it in, or #f, and SERIES the names of its series.
  (define-record-type candidate
    (sealed #t)
    (fields id sport start length original place format device fixed chosen (mutable series)))

  ;; A longer recording matches nothing, so that the ones that may match
  ;; another are all near it in time.
  (define longest (* 7 24 60 60 1000))

  (define (family sport)
    (case sport
      [(running trail-running track-running treadmill-running) 'run]
      [(cycling mountain-biking gravel-cycling indoor-cycling virtual-cycling) 'ride]
      [(walking hiking) 'walk]
      [(pool-swimming open-water-swimming) 'swim]
      [(rowing indoor-rowing) 'row]
      [else sport]))

  (define (compatible? a b)
    (or (eq? a 'other) (eq? b 'other) (eq? (family a) (family b))))

  (define (end c) (+ (candidate-start c) (candidate-length c)))

  (define (shared a b) (- (min (end a) (end b)) (max (candidate-start a) (candidate-start b))))

  ;; Whether A and B share at least 80% of the shorter one's time and their
  ;; sports can be of one workout.
  (define (matches? a b)
    (and (compatible? (candidate-sport a) (candidate-sport b))
         (<= (candidate-length a) longest)
         (<= (candidate-length b) longest)
         (let ([both (shared a b)])
           (and (> both 0) (>= (* 5 both) (* 4 (min (candidate-length a) (candidate-length b))))))))

  (define (content<? a b)
    (cond
      [(not (= (candidate-start a) (candidate-start b))) (< (candidate-start a) (candidate-start b))]
      [(not (string=? (candidate-original a) (candidate-original b))) (string<? (candidate-original a) (candidate-original b))]
      [else (< (candidate-place a) (candidate-place b))]))

  (define-record-type cluster
    (sealed #t)
    (fields (mutable members) (mutable fixed)))

  ;; Never by itself: two parts of one file, two sports that cannot be one
  ;; workout, or what the user put in two workouts.
  (define (can-join? a b)
    (and (not (and (cluster-fixed a) (cluster-fixed b)))
         (for-all (lambda (x)
                    (for-all (lambda (y)
                               (and (not (string=? (candidate-original x) (candidate-original y)))
                                    (compatible? (candidate-sport x) (candidate-sport y))))
                      (cluster-members b)))
           (cluster-members a))))

  ;; CANDIDATES in clusters, each a list. Recordings the user put in one
  ;; workout are one; the others join by matching, the closest pairs first,
  ;; and those of no sport last, so that one of them never keeps two apart.
  (define (group candidates)
    (let* ([sorted (list->vector (list-sort content<? candidates))]
           [n (vector-length sorted)]
           [of (make-eqv-hashtable)]
           [by-number (make-eqv-hashtable)]
           [join! (lambda (into from)
                    (cluster-members-set! into (append (cluster-members into) (cluster-members from)))
                    (cluster-fixed-set! into (or (cluster-fixed into) (cluster-fixed from)))
                    (for-each (lambda (c) (hashtable-set! of (candidate-id c) into)) (cluster-members from)))])
      (do ([i 0 (+ i 1)]) ((= i n))
        (let* ([c (vector-ref sorted i)] [fixed (candidate-fixed c)]
               [own (make-cluster (list c) fixed)]
               [same (and fixed (hashtable-ref by-number fixed #f))])
          (hashtable-set! of (candidate-id c) own)
          (cond
            [same (join! same own)]
            [fixed (hashtable-set! by-number fixed own)])))
      (let ([pairs
             (let loop ([i 0] [out '()])
               (if (= i n)
                   out
                   (let ([a (vector-ref sorted i)])
                     (let next ([j (+ i 1)] [out out])
                       (if (or (= j n) (> (candidate-start (vector-ref sorted j)) (end a)))
                           (loop (+ i 1) out)
                           (let ([b (vector-ref sorted j)])
                             (next (+ j 1)
                               (if (matches? a b)
                                   (cons (vector (if (or (eq? (candidate-sport a) 'other) (eq? (candidate-sport b) 'other)) 1 0)
                                           (- (shared a b)) i j)
                                     out)
                                   out))))))))])
        (for-each
          (lambda (pair)
            (let ([a (hashtable-ref of (candidate-id (vector-ref sorted (vector-ref pair 2))) #f)]
                  [b (hashtable-ref of (candidate-id (vector-ref sorted (vector-ref pair 3))) #f)])
              (when (and (not (eq? a b)) (can-join? a b))
                (join! a b))))
          (list-sort (lambda (x y) (keys<? (vector->list x) (vector->list y))) pairs)))
      (let ([seen (make-eq-hashtable)])
        (let loop ([i 0] [out '()])
          (if (= i n)
              (reverse out)
              (let ([its (hashtable-ref of (candidate-id (vector-ref sorted i)) #f)])
                (if (hashtable-ref seen its #f)
                    (loop (+ i 1) out)
                    (begin
                      (hashtable-set! seen its #t)
                      (loop (+ i 1) (cons (cluster-members its) out))))))))))

  (define (number members)
    "Returns the number of the workout of MEMBERS: the one the user put them in, or the lowest of their own."
    (or (exists candidate-fixed members)
        (fold-left min (candidate-id (car members)) (map candidate-id (cdr members)))))

  (define (keys<? a b)
    (and (pair? a)
         (or (< (car a) (car b))
             (and (= (car a) (car b)) (keys<? (cdr a) (cdr b))))))

  (define sensors '(power heart-rate latitude cadence altitude temperature))

  (define (rank c source-rank)
    (let* ([series (candidate-series c)]
           [has (lambda (name) (if (memq name series) 0 1))])
      (list
        (if (candidate-chosen c) 0 1)
        (source-rank (candidate-device c))
        ;; A device's own file, then one an app made of it, then figures alone.
        (cond [(null? series) 2] [(string=? (candidate-format c) "fit") 0] [else 1])
        (- (length (filter (lambda (name) (memq name series)) sensors)))
        (has 'power)
        (has 'heart-rate)
        (has 'latitude)
        (- (candidate-length c))
        (candidate-id c))))

  ;; MEMBERS, the first to be preferred first. SOURCE-RANK gives a device's
  ;; place in the user's order of sources, after all of them for another.
  (define (main-order members source-rank)
    (map cdr
      (list-sort (lambda (a b) (keys<? (car a) (car b)))
        (map (lambda (c) (cons (rank c source-rank) c)) members))))

  ;; The milliseconds covered by any of MEMBERS.
  (define (covered members)
    (let loop ([rest (list-sort (lambda (a b) (< (candidate-start a) (candidate-start b))) members)]
               [from #f] [to #f] [total 0])
      (cond
        [(null? rest) (if from (+ total (- to from)) total)]
        [(and to (<= (candidate-start (car rest)) to))
         (loop (cdr rest) from (max to (end (car rest))) total)]
        [else
         (loop (cdr rest) (candidate-start (car rest)) (end (car rest)) (if from (+ total (- to from)) total))])))

  ;; The one of ORDER, as main-order gives it, that the workout is judged by:
  ;; the user's choice, else the first that covers 80% of its time.
  (define (main-of order)
    (let ([whole (covered order)])
      (or (find candidate-chosen order)
          (find (lambda (c) (>= (* 5 (candidate-length c)) (* 4 whole))) order)
          (car order))))

  ;; How far apart two samples of one stretch may be for a value between
  ;; them to be told, and how far past a stretch's end its last value holds,
  ;; in seconds.
  (define bridged 60.0)
  (define near 2.0)

  ;; The values of a donor at the times of TIMES, seconds on the main's
  ;; clock, the donor's clock being OFFSET seconds behind it: NaN where the
  ;; donor was not recording. TIME, STRETCH and VALUES are the donor's, and
  ;; BETWEEN? says whether a value between two samples lies between theirs.
  (define (line-up times offset time stretch values between?)
    (let* ([known (let loop ([i (- (flvector-length values) 1)] [out '()])
                    (if (< i 0)
                        (list->vector out)
                        (loop (- i 1) (if (flnan? (flvector-ref values i)) out (cons i out)))))]
           [m (vector-length known)]
           [at (lambda (k) (flvector-ref time (vector-ref known k)))]
           [of (lambda (k) (flvector-ref values (vector-ref known k)))]
           [same-stretch? (lambda (j k) (fl= (flvector-ref stretch (vector-ref known j)) (flvector-ref stretch (vector-ref known k))))]
           [out (make-flvector (flvector-length times) +nan.0)])
      (let loop ([i 0] [j -1])
        (if (= i (flvector-length times))
            out
            (let* ([u (fl+ (flvector-ref times i) offset)]
                   [j (let on ([j j]) (if (and (< (+ j 1) m) (fl<= (at (+ j 1)) u)) (on (+ j 1)) j))]
                   [before (and (>= j 0) j)]
                   [after (and (< (+ j 1) m) (+ j 1))])
              (cond
                [(and before after (same-stretch? before after) (fl<= (fl- (at after) (at before)) bridged))
                 (let ([share (fl/ (fl- u (at before)) (fl- (at after) (at before)))])
                   (flvector-set! out i
                     (if between?
                         (fl+ (of before) (fl* share (fl- (of after) (of before))))
                         (of (if (fl< share 0.5) before after)))))]
                [(and before (fl<= (fl- u (at before)) near)) (flvector-set! out i (of before))]
                [(and after (fl<= (fl- (at after) u) near)) (flvector-set! out i (of after))])
              (loop (+ i 1) j)))))))
