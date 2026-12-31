#!tuna
(plugin (ui graph))

;; Every graph is drawn in one box, which CSS stretches to the element.
(define graph-width 1000)
(define graph-height 400)

(define (%known? x) (not (flnan? x)))

(define (%height-of v low high)
  (let ([share (flmax 0.0 (flmin 1.0 (fl/ (fl- v low) (fl- high low))))])
    (fx- graph-height (flonum->fixnum (flround (fl* share (fixnum->flonum graph-height)))))))

;; One point for each place across, since a page shows no more.
(define (%runs along heights low high stretch)
  (let* ([n (flvector-length heights)] [last (flvector-ref along (fx- n 1))]
         [place (lambda (i)
                  (flonum->fixnum (flround (fl* (fixnum->flonum graph-width) (fl/ (flvector-ref along i) (if (fl> last 0.0) last 1.0))))))])
    (let loop ([i 0] [run '()] [out '()])
      (define (ended) (if (null? run) out (cons (reverse run) out)))
      (cond
        [(fx= i n) (reverse (ended))]
        [(not (%known? (flvector-ref heights i))) (loop (fx+ i 1) '() (ended))]
        [(and stretch (pair? run) (not (fl= (flvector-ref stretch i) (flvector-ref stretch (fx- i 1)))))
         (let ([out (ended)]) (set! run '()) (loop i '() out))]
        [else
         (let ([x (place i)])
           (let gather ([j i] [sum 0.0])
             (if (and (fx< j n) (fx= (place j) x) (%known? (flvector-ref heights j))
                      (or (fx= j i) (not stretch) (fl= (flvector-ref stretch j) (flvector-ref stretch i))))
                 (gather (fx+ j 1) (fl+ sum (flvector-ref heights j)))
                 (loop j (cons (cons x (%height-of (fl/ sum (fixnum->flonum (fx- j i))) low high)) run) out))))]))))

;; Steps from point to point take fewer bytes than places, and a minus
;; sign parts two numbers.
(define (%put-steps run p)
  (let loop ([before (car run)] [rest (cdr run)] [first? #t])
    (unless (null? rest)
      (let ([dx (fx- (caar rest) (car before))] [dy (fx- (cdar rest) (cdr before))])
        (put-string p (if first? "l" " "))
        (display dx p)
        (unless (fx< dy 0) (put-char p #\space))
        (display dy p)
        (loop (car rest) (cdr rest) #f)))))

(define (paths along heights low high stretch)
  (let ([runs (%runs along heights low high stretch)])
    (let-values ([(line line-text) (open-string-output-port)] [(area area-text) (open-string-output-port)])
      (for-each
        (lambda (run)
          (fprintf line "M~a ~a" (caar run) (cdar run))
          (%put-steps run line)
          ;; One point alone would draw nothing.
          (when (null? (cdr run)) (put-string line "h1"))
          (fprintf area "M~a ~aV~a" (caar run) graph-height (cdar run))
          (%put-steps run area)
          (fprintf area "V~aZ" graph-height))
        runs)
      (values (line-text) (area-text)))))

(define (round-step span count)
  (let* ([raw (/ span count)] [ten (expt 10 (exact (floor (log raw 10))))])
    (or (find (lambda (step) (>= step raw)) (map (lambda (k) (* k ten)) '(1 2 5/2 5 10))) (* 10 ten))))

(define (%clear? v low high) (< 0.1 (/ (- v low) (- high low)) 0.93))

(define (%every-other items) (if (null? items) '() (cons (car items) (if (null? (cdr items)) '() (%every-other (cddr items))))))

(define (levels low high per)
  (let ([some (%levels-of low high per 4)]) (if (null? some) (%levels-of low high per 8) some)))

(define (%levels-of low high per count)
  (let* ([step (round-step (* per (- high low)) count)]
         [all (let loop ([v (* step (ceiling (/ (* low per) step)))] [out '()])
                (if (> v (* high per)) (reverse out) (loop (+ v step) (cons (/ v per) out))))]
         [free (filter (lambda (v) (%clear? v low high)) all)])
    (if (> (length free) 3) (%every-other free) free)))

;; Even steps of pace crowd at the slow end, so only those with room
;; between them stay.
(define (pace-levels low high metres)
  (let ([slowest (min 7200.0 (/ metres (max low 0.15)))] [fastest (/ metres high)])
    (let try ([steps '(300 120 60 30 15 10 5)])
      (let* ([step (car steps)]
             [kept (let loop ([pace (* step (ceiling (/ fastest step)))] [above #f] [out '()])
                     (if (> pace slowest)
                         (reverse out)
                         (let* ([speed (/ metres pace)] [share (/ (- speed low) (- high low))])
                           (if (and (%clear? speed low high) (or (not above) (> (- above share) 0.24)))
                               (loop (+ pace step) share (cons speed out))
                               (loop (+ pace step) above out)))))])
        (if (or (null? (cdr steps)) (and (pair? kept) (pair? (cdr kept)))) kept (try (cdr steps)))))))

(define (ticks span steps most)
  (let ([step (or (find (lambda (step) (<= (/ span step) most)) steps) (round-step span most))])
    (let loop ([v step] [out '()])
      (if (>= v (* 0.985 span)) (reverse out) (loop (+ v step) (cons (cons (/ v span) v) out))))))
