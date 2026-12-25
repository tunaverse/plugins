(library (top graph)
  (export time-slots linear-scale logarithmic-scale round-top area-path bars-path)
  (import (chezscheme))

  (define (break-between? breaks after to)
    (exists (lambda (b) (and (< after b) (<= b to))) breaks))

  (define (fill-between! slots a va b vb)
    (let loop ([i (fxmax 0 (fx+ a 1))])
      (when (fx< i b)
        (vector-set! slots i (+ va (* (- vb va) (/ (fx- i a) (fx- b a)))))
        (loop (fx+ i 1)))))

  ;; The count comes from the two times alone, so no later reading moves one
  ;; reading against another. Readings at the step's own pace are counted
  ;; from one to the next: on a grid, one near a slot's edge, as after the
  ;; clock drifted from the timer's, would share a slot or skip one.
  ;; Readings closer than that, as when another has the source read more
  ;; often, are counted on a fixed grid, so that a slot stays a step long.
  (define (slots-between before after step)
    (let ([gap (/ (- after before) step)])
      (if (< gap 3/4)
          (exact (- (floor (/ after step)) (floor (/ before step))))
          (max 1 (exact (round gap))))))

  ;; POINTS are pairs of a time and a value, oldest first, NEWEST the time
  ;; of the source's last reading, whose slot is the last, and BREAKS the
  ;; times at which readings stopped. A slot shows the first reading in it,
  ;; so that a later one changes nothing drawn. Slots between two readings
  ;; are filled from both; those across a break stay #f, as do those after
  ;; the last point, as nothing was read there.
  (define (time-slots points breaks newest step count)
    (let ([slots (make-vector count #f)])
      (let loop ([points (reverse points)] [later (cons newest #f)] [at (fx- count 1)])
        (unless (null? points)
          (let* ([point (car points)] [slot (fx- at (slots-between (car point) (car later) step))])
            (when (and (cdr later) (fx< (fx+ slot 1) at) (not (break-between? breaks (car point) (car later))))
              (fill-between! slots slot (cdr point) at (cdr later)))
            (when (fx>= slot 0)
              (vector-set! slots slot (cdr point))
              (loop (cdr points) point slot)))))
      slots))

  (define (within low v high) (max low (min high v)))

  (define (linear-scale top height)
    (lambda (v) (exact (round (* height (within 0 (/ v top) 1))))))

  ;; A value under LEAST is drawn as nothing, and every other as
  ;; something, though it be under LOW, the scale's foot.
  (define (logarithmic-scale least low top height)
    (let ([whole (log (/ top low))])
      (lambda (v)
        (if (< v least) 0 (exact (round (within 1 (* height (/ (log (/ v low)) whole)) height)))))))

  ;; The least of TOPS, in order, that PEAK stays under, with ROOM the
  ;; share of a top it may fill, else the last.
  (define (round-top peak tops room)
    (or (find (lambda (top) (<= peak (* room top))) tops)
        (car (last-pair tops))))

  ;; HEIGHTS are in tenths where FINE?, written with a point and no zero
  ;; before it.
  (define (put-height h fine? p)
    (cond
      [(not fine?) (display h p)]
      [(fx< h 0) (write-char #\- p) (put-height (fx- h) #t p)]
      [else
       (let ([whole (fxdiv h 10)] [tenth (fxmod h 10)])
         (when (or (fx> whole 0) (fx= tenth 0)) (display whole p))
         (when (fx> tenth 0) (write-char #\. p) (display tenth p)))]))

  ;; Relative steps of one, since a sample then costs a few bytes: a minus
  ;; sign parts two numbers, so only a step down needs a space.
  (define (put-steps heights from to sign fine? p)
    (let loop ([i (fx+ from 1)] [first? #t])
      (when (fx<= i to)
        (let ([dy (fx* sign (fx- (vector-ref heights i) (vector-ref heights (fx- i 1))))])
          (display (if first? "l1" " 1") p)
          (unless (fx< dy 0) (write-char #\space p))
          (put-height dy fine? p)
          (loop (fx+ i 1) #f)))))

  (define (run-end heights from)
    (let loop ([i from])
      (if (and (fx< (fx+ i 1) (vector-length heights)) (vector-ref heights (fx+ i 1))) (loop (fx+ i 1)) i)))

  ;; The path fills from a base outside the picture and starts and ends
  ;; one step outside it, so a stroke draws the readings' line and not
  ;; the area's other sides. The y axis runs down, so a graph that stands
  ;; on its base has its heights taken from HEIGHT. SCALE gives a value's
  ;; height, in tenths where FINE?.
  (define (area-path slots scale height hanging? fine?)
    (let* ([heights (vector-map (lambda (v) (and v (scale v))) slots)] [last (fx- (vector-length heights) 1)]
           [full (if fine? (fx* 10 height) height)] [y (lambda (h) (if hanging? h (fx- full h)))] [base (if hanging? -9 (fx+ height 9))])
      (let-values ([(p text) (open-string-output-port)])
        (let loop ([from 0])
          (cond
            [(fx> from last) (void)]
            [(not (vector-ref heights from)) (loop (fx+ from 1))]
            [else
             (let ([to (run-end heights from)])
               (fprintf p "M~a ~aV" (if (fx= from 0) -1 from) base)
               (put-height (y (vector-ref heights from)) fine? p)
               (when (fx= from 0) (display "h1" p))
               (put-steps heights from to (if hanging? 1 -1) fine? p)
               (when (or (fx= to last) (fx= from to)) (display "h1" p))
               (fprintf p "V~a" base)
               (loop (fx+ to 1)))]))
        (text))))

  ;; One upright stroke, three wide, for each of VALUES, oldest first, the
  ;; newest at the last of COUNT places four apart; nothing for #f or a
  ;; height of 0.
  (define (bars-path values count scale height)
    (let-values ([(p text) (open-string-output-port)])
      (let loop ([values values] [place (fx- count (length values))])
        (unless (null? values)
          (let ([h (if (car values) (scale (car values)) 0)])
            (when (fx> h 0) (fprintf p "M~a.5 ~av-~a" (fx+ (fx* 4 place) 1) height h)))
          (loop (cdr values) (fx+ place 1))))
      (text))))
