#!tuna
(plugin (calendar lanes))

;; A box is drawn at least this many minutes high.
(define %least-length 15)

;; Events that start less than this after one another stand side by side.
;; Starting a group later than that lets it lie over the groups before
;; without covering their first half hour, where a title is.
(define %together 30)

;; A box covered sooner than this after its start has no room for a second
;; line.
(define %second-line 45)

;; The stylesheet has a rule for each of these counts of lanes a column may
;; have room for.
(define %capacities '(2 3 4 5 6 7 8 9 10 12 14 16 20 24))

(define-record-type (%group %make-group group?)
  (sealed #t)
  (fields (immutable depth group-depth) (immutable lanes group-lanes) (immutable boxes group-boxes)))

(define-record-type (%box %make-box box?)
  (sealed #t)
  (fields (immutable index box-index) (immutable lane box-lane) (immutable span box-span)
          (immutable bare? box-bare?)))

(define (%end interval) (max (cdr interval) (+ (car interval) %least-length)))

(define (%overlap? a b) (and (< (car a) (%end b)) (< (car b) (%end a))))

(define (%overlaps-any? interval entries) (exists (lambda (e) (%overlap? interval (cdr e))) entries))

(define (%together-groups sorted)
  (let loop ([rest sorted] [group '()] [out '()])
    (define (closed) (if (null? group) out (cons (reverse group) out)))
    (cond
      [(null? rest) (reverse (closed))]
      [(and (pair? group)
            (< (- (car (cdr (car rest))) (car (cdr (car group)))) %together)
            (%overlaps-any? (cdr (car rest)) group))
       (loop (cdr rest) (cons (car rest) group) out)]
      [else (loop (cdr rest) (list (car rest)) (closed))])))

(define (%place group)
  (let loop ([rest group] [lanes '()] [placed '()])
    (if (null? rest)
        (values (reverse placed) lanes)
        (let ([entry (car rest)])
          (let free ([i 0] [tail lanes] [before '()])
            (cond
              [(null? tail)
               (loop (cdr rest) (reverse (cons (list entry) before)) (cons i placed))]
              [(%overlaps-any? (cdr entry) (car tail))
               (free (+ i 1) (cdr tail) (cons (car tail) before))]
              [else
               (loop (cdr rest) (append (reverse before) (cons (cons entry (car tail)) (cdr tail))) (cons i placed))]))))))

(define (%span interval lane lanes)
  (let loop ([i (+ lane 1)])
    (if (or (>= i (length lanes)) (%overlaps-any? interval (list-ref lanes i)))
        (- i lane)
        (loop (+ i 1)))))

(define (%depth group below)
  (fold-left (lambda (depth earlier)
               (if (exists (lambda (e) (%overlaps-any? (cdr e) (car earlier))) group)
                   (max depth (+ 1 (cdr earlier)))
                   depth))
    0 below))

(define (%covered? interval above)
  (exists (lambda (e)
            (and (< (car (cdr e)) (+ (car interval) %second-line)) (%overlap? interval (cdr e))))
    above))

(define (%group-of group depth above)
  (let-values ([(placed lanes) (%place group)])
    (%make-group depth (length lanes)
      (map (lambda (entry lane)
             (%make-box (car entry) lane (%span (cdr entry) lane lanes) (%covered? (cdr entry) above)))
        group placed))))

(define (groups intervals)
  "Returns the groups that INTERVALS, pairs of a start and an end in minutes, stand in, the ones drawn lowest first. A group has a depth, a number of lanes and a box for each of its intervals, in order of their starts, which names the interval by its index."
  (let ([sorted (list-sort (lambda (a b)
                             (or (< (cadr a) (cadr b)) (and (= (cadr a) (cadr b)) (> (cddr a) (cddr b)))))
                  (map cons (iota (length intervals)) intervals))])
    (let loop ([rest (%together-groups sorted)] [below '()] [out '()])
      (if (null? rest)
          (reverse out)
          (let* ([group (car rest)] [depth (%depth group below)])
            (loop (cdr rest)
              (cons (cons group depth) below)
              (cons (%group-of group depth (apply append (cdr rest))) out)))))))

(define (over lanes)
  "Returns the counts of lanes of room at which a group of LANES lanes shows a count of the ones left out."
  (filter (lambda (k) (< k lanes)) %capacities))

(define (gone lanes lane)
  "Returns the counts of lanes of room at which the box in LANE of a group of LANES lanes is left out: the last lane there is room for holds the count."
  (filter (lambda (k) (>= lane (- k 1))) (over lanes)))

(define (rows spans)
  "Returns, for each of SPANS, pairs of a first and a last-but-one column, in their order, the row it takes: the first one free."
  (let loop ([rest spans] [taken '()] [out '()])
    (if (null? rest)
        (reverse out)
        (let* ([span (car rest)]
               [row (let free ([r 0])
                      (if (exists (lambda (t) (and (= (car t) r) (< (car span) (cddr t)) (< (cadr t) (cdr span)))) taken)
                          (free (+ r 1))
                          r))])
          (loop (cdr rest) (cons (cons* row (car span) (cdr span)) taken) (cons row out))))))
