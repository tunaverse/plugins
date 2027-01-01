(library (health graph)
  (export graph-width graph-height y-share at-x at-y bar-path line-path dot-paths band-path average-path rules-path rects-path)
  (import (chezscheme) (health series))

  ;; Every graph is drawn in a box of this size and stretched to its place.
  (define graph-width 1000)
  (define graph-height 100)

  (define (%n v) (format "~,1f" (inexact v)))
  (define (%nn v) (format "~,2f" (inexact v)))

  (define (at-x share) (%n (* share graph-width)))

  (define (y-share v low high)
    "How far down the box V stands, from 0 at the top to 1 at the foot, the scale running from LOW to HIGH."
    (- 1 (max 0 (min 1 (/ (- v low) (if (> high low) (- high low) 1))))))

  (define (at-y v low high) (%nn (* graph-height (y-share v low high))))

  (define (bar-path marks low high part?)
    "A filled path of MARKS standing on the foot, parted where PART?, else joined where they touch."
    (let-values ([(port text) (open-string-output-port)])
      (if part?
          (for-each (lambda (m)
                      (let ([gap (* (mark-width m) 0.14)])
                        (fprintf port "M~a ~aV~aH~aV~aZ" (at-x (+ (mark-x m) gap)) graph-height (at-y (mark-value m) low high)
                          (at-x (+ (mark-x m) (mark-width m) (- gap))) graph-height)))
            marks)
          (let loop ([marks marks] [end #f])
            (cond
              [(null? marks) (when end (fprintf port "V~a" graph-height))]
              [else
               (let ([m (car marks)])
                 (unless (and end (< (abs (- (mark-x m) end)) 1/1000000))
                   (when end (fprintf port "V~a" graph-height))
                   (fprintf port "M~a ~a" (at-x (mark-x m)) graph-height))
                 (fprintf port "V~aH~a" (at-y (mark-value m) low high) (at-x (+ (mark-x m) (mark-width m))))
                 (loop (cdr marks) (+ (mark-x m) (mark-width m))))])))
      (text)))

  (define (%middle m) (at-x (+ (mark-x m) (/ (mark-width m) 2))))

  ;; A line breaks where nothing was measured for longer than GAP days.
  (define (%joined marks gap)
    (let loop ([marks marks] [before #f] [out '()])
      (if (null? marks)
          (reverse out)
          (let* ([m (car marks)] [joined? (and before (<= (- (mark-day m) (mark-day before)) gap))])
            (loop (cdr marks) m (cons (cons m joined?) out))))))

  (define (line-path marks low high gap)
    (let-values ([(port text) (open-string-output-port)])
      (for-each (lambda (pair)
                  (let ([m (car pair)])
                    (fprintf port "~a~a ~a" (if (cdr pair) "L" "M") (%middle m) (at-y (mark-value m) low high))))
        (%joined marks gap))
      (text)))

  ;; The two are apart, since a narrow graph leaves out the first and a
  ;; lone mark would be lost without its dot.
  (define (dot-paths marks low high gap all?)
    "A dot for each of MARKS a line reaches, empty unless ALL?, and as a second value one for each that none does."
    (let-values ([(joined joined-text) (open-string-output-port)]
                 [(lone lone-text) (open-string-output-port)])
      (let loop ([pairs (%joined marks gap)])
        (unless (null? pairs)
          (let* ([m (car (car pairs))]
                 [alone? (and (not (cdr (car pairs))) (or (null? (cdr pairs)) (not (cdr (cadr pairs)))))]
                 [port (cond [alone? lone] [all? joined] [else #f])])
            (when port
              (fprintf port "M~a ~ah0" (%middle m) (at-y (mark-value m) low high))))
          (loop (cdr pairs))))
      (values (joined-text) (lone-text))))

  (define (band-path marks low high)
    "From each mark's low to its high, or from its second number to its first."
    (let-values ([(port text) (open-string-output-port)])
      (for-each
        (lambda (m)
          (let ([bottom (or (mark-second m) (mark-low m))] [top (if (mark-second m) (mark-value m) (mark-high m))])
            (when (and bottom top (< bottom top))
              (fprintf port "M~a ~aV~aH~aV~aZ" (at-x (+ (mark-x m) (* 0.14 (mark-width m)))) (at-y bottom low high)
                (at-y top low high) (at-x (+ (mark-x m) (* 0.86 (mark-width m)))) (at-y bottom low high)))))
        marks)
      (text)))

  (define (average-path marks averages low high days)
    (let-values ([(port text) (open-string-output-port)])
      (let loop ([marks marks] [averages averages] [before #f] [on? #f])
        (unless (null? marks)
          (let ([m (car marks)] [a (car averages)])
            (cond
              [(not a) (loop (cdr marks) (cdr averages) m #f)]
              [else
               (let ([gap? (and before (> (- (mark-day m) (mark-day before)) (/ (* days (if (mark-week? m) 7 1)) 2)))])
                 (fprintf port "~a~a ~a" (if (and on? (not gap?)) "L" "M") (%middle m) (at-y a low high))
                 (loop (cdr marks) (cdr averages) m #t))]))))
      (text)))

  (define (rules-path xs ys)
    "Upright lines at the shares XS and level ones at the heights YS of the box."
    (string-append
      (apply string-append (map (lambda (x) (format "M~a 0V~a" (at-x x) graph-height)) xs))
      (apply string-append (map (lambda (y) (format "M0 ~aH~a" (%nn y) graph-width)) ys))))

  (define (rects-path rects)
    "A path of rectangles, each a list of its left, right, top and bottom in the box."
    (let-values ([(port text) (open-string-output-port)])
      (for-each (lambda (r)
                  (apply (lambda (left right top bottom)
                           (fprintf port "M~a ~aH~aV~aH~aZ" (%n left) (%nn top) (%n right) (%nn bottom) (%n left)))
                    r))
        rects)
      (text))))
