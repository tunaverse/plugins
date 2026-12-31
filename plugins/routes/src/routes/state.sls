(library (routes state)
  (export sports empty-state state-sport state-preferences state-name state-notes state-id state-points state-legs
          state-lineage
          with-state position point point-position point-name point-note point-with
          given? given-id stretch-keys stretch-ends
          append-point insert-point move-point delete-points reorder-point reverse-route close-loop out-and-back
          set-start set-straight)
  (import (chezscheme))

  ;; A route is plain data, so it is written as it stands: its sport,
  ;; preferences, name, notes, the id it was saved under, its points, each
  ;; #(longitude latitude name note), and the stretches between them, each
  ;; routed, straight or (given . ID), a line kept as it came. A route not
  ;; saved yet has no id, so its lineage is what tells it from another.

  (define sports '(hiking running cycling road gravel mtb hand))

  (define (empty-state sport preferences)
    (vector sport preferences #f #f #f '() '() (gensym->unique-string (gensym))))

  (define (state-sport s) (vector-ref s 0))
  (define (state-preferences s) (vector-ref s 1))
  (define (state-name s) (vector-ref s 2))
  (define (state-notes s) (vector-ref s 3))
  (define (state-id s) (vector-ref s 4))
  (define (state-points s) (vector-ref s 5))
  (define (state-legs s) (vector-ref s 6))
  (define (state-lineage s) (vector-ref s 7))

  (define (with-state s . changes)
    "Returns S with the named fields of CHANGES, keys and values in turn."
    (let ([v (vector-copy s)])
      (let loop ([changes changes])
        (unless (null? changes)
          (vector-set! v
            (case (car changes)
              [(sport) 0] [(preferences) 1] [(name) 2] [(notes) 3] [(id) 4] [(points) 5] [(legs) 6] [(lineage) 7])
            (cadr changes))
          (loop (cddr changes))))
      v))

  (define (%rounded degrees) (/ (round (* degrees 1000000)) 1000000.0))

  (define (position lon lat) (cons (%rounded (inexact lon)) (%rounded (inexact lat))))

  (define (point at name note) (vector (car at) (cdr at) name note))
  (define (point-position p) (cons (vector-ref p 0) (vector-ref p 1)))
  (define (point-name p) (vector-ref p 2))
  (define (point-note p) (vector-ref p 3))
  (define (point-with p name note) (vector (vector-ref p 0) (vector-ref p 1) name note))

  (define (given? leg) (and (pair? leg) (eq? (car leg) 'given)))
  (define (given-id leg) (cdr leg))

  (define (stretch-ends s i)
    (values (point-position (list-ref (state-points s) i)) (point-position (list-ref (state-points s) (+ i 1)))))

  ;; What a stretch was worked out from, so that a change asks again only for
  ;; what it changed.
  (define (stretch-keys s)
    "Returns the key of each stretch of S, a string."
    (let loop ([points (state-points s)] [legs (state-legs s)])
      (if (null? legs)
          '()
          (let ([leg (car legs)] [from (point-position (car points))] [to (point-position (cadr points))])
            (cons (format "~s"
                    (cond
                      [(given? leg) leg]
                      [(or (eq? leg 'straight) (eq? (state-sport s) 'hand)) (list 'straight from to)]
                      [else (list 'routed (state-sport s) (state-preferences s) from to)]))
              (loop (cdr points) (cdr legs)))))))

  (define (%without-given leg) (if (given? leg) 'routed leg))

  (define (%replace items i new) (append (list-head items i) (list new) (list-tail items (+ i 1))))

  (define (append-point s p straight?)
    (with-state s
      'points (append (state-points s) (list p))
      'legs (if (null? (state-points s)) '() (append (state-legs s) (list (if straight? 'straight 'routed))))))

  (define (insert-point s index p)
    "Returns S with P at INDEX, splitting the stretch before it."
    (let ([points (state-points s)] [legs (state-legs s)])
      (if (or (= index 0) (= index (length points)))
          (with-state s
            'points (append (list-head points index) (list p) (list-tail points index))
            'legs (if (null? points) '() (if (= index 0) (cons 'routed legs) (append legs (list 'routed)))))
          (let ([leg (%without-given (list-ref legs (- index 1)))])
            (with-state s
              'points (append (list-head points index) (list p) (list-tail points index))
              'legs (append (list-head legs (- index 1)) (list leg leg) (list-tail legs index)))))))

  (define (move-point s i at)
    (let* ([points (state-points s)] [legs (state-legs s)] [last (- (length points) 1)]
           ;; A loop's start is its end too, or a drag of it would open the loop.
           [moved (if (and (> last 1) (%loop? s) (or (= i 0) (= i last))) (list 0 last) (list i))])
      (with-state s
        'points (map (lambda (p k) (if (memv k moved) (point at (point-name p) (point-note p)) p))
                  points (iota (length points)))
        'legs (map (lambda (leg k) (if (or (memv k moved) (memv (+ k 1) moved)) (%without-given leg) leg))
                legs (iota (length legs))))))

  ;; A stretch between two points still beside each other stays as it was.
  (define (%relink s points)
    (let ([old (let loop ([points (state-points s)] [legs (state-legs s)])
                 (if (null? legs)
                     '()
                     (cons (cons (cons (car points) (cadr points)) (car legs)) (loop (cdr points) (cdr legs)))))])
      (with-state s
        'points points
        'legs (let loop ([points points])
                (if (or (null? points) (null? (cdr points)))
                    '()
                    (cons (cond
                            [(find (lambda (e) (and (eq? (car (car e)) (car points)) (eq? (cdr (car e)) (cadr points)))) old) => cdr]
                            [else (%straight-between s (car points) (cadr points))])
                      (loop (cdr points))))))))

  ;; A join of two straight stretches stays straight.
  (define (%straight-between s a b)
    (let ([n (length (state-points s))])
      (let loop ([points (state-points s)] [i 0] [from #f] [to #f])
        (if (null? points)
            (if (and from to
                     (< from to)
                     (for-all (lambda (k) (eq? (list-ref (state-legs s) k) 'straight))
                       (map (lambda (k) (+ from k)) (iota (- to from)))))
                'straight
                'routed)
            (loop (cdr points) (+ i 1) (if (eq? (car points) a) i from) (if (eq? (car points) b) i to))))))

  (define (delete-points s indices)
    (%relink s (let loop ([points (state-points s)] [i 0])
                 (cond [(null? points) '()]
                       [(memv i indices) (loop (cdr points) (+ i 1))]
                       [else (cons (car points) (loop (cdr points) (+ i 1)))]))))

  (define (reorder-point s from to)
    "Returns S with the point at FROM moved to the place TO."
    (let* ([points (state-points s)]
           [p (list-ref points from)]
           [rest (append (list-head points from) (list-tail points (+ from 1)))])
      (%relink s (append (list-head rest to) (list p) (list-tail rest to)))))

  (define (reverse-route s flip)
    "Returns S backwards; FLIP gives the stretch for a given one walked the other way."
    (with-state s
      'points (reverse (state-points s))
      'legs (map (lambda (leg) (if (given? leg) (flip leg) leg)) (reverse (state-legs s)))))

  (define (%loop? s)
    (let ([points (state-points s)])
      (and (pair? points) (pair? (cdr points))
           (equal? (point-position (car points)) (point-position (car (last-pair points)))))))

  (define (close-loop s)
    (let ([points (state-points s)])
      (if (or (null? points) (null? (cdr points)) (%loop? s))
          s
          (append-point s (point-with (vector-copy (car points)) #f #f) #f))))

  (define (out-and-back s flip)
    (let ([points (state-points s)])
      (if (or (null? points) (null? (cdr points)))
          s
          (with-state s
            'points (append points (map vector-copy (cdr (reverse points))))
            'legs (append (state-legs s)
                          (map (lambda (leg) (if (given? leg) (flip leg) leg)) (reverse (state-legs s))))))))

  (define (set-start s i)
    "Returns the loop S begun at its point I."
    (unless (%loop? s) (assertion-violation 'routes:set-start! "the route is not a loop" s))
    (let* ([points (list-head (state-points s) (- (length (state-points s)) 1))]
           [legs (state-legs s)]
           [i (mod i (length points))])
      (with-state s
        'points (let ([turned (append (list-tail points i) (list-head points i))])
                  (append turned (list (vector-copy (car turned)))))
        'legs (append (list-tail legs i) (list-head legs i)))))

  (define (set-straight s i straight?)
    (with-state s 'legs (%replace (state-legs s) i (if straight? 'straight 'routed)))))
