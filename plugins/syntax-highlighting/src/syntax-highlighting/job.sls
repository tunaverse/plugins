(library (syntax-highlighting job)
  (export serve position-mapping)
  (import (chezscheme) (document) (buffers spans))

  ;; A file buffer's text sits in one root node, one position after its
  ;; offset, which spares a search of the tree for each span.
  (define (position-mapping doc n)
    (let ([size (document:length doc)])
      (cond
        [(fx= size n) (values (lambda (offset) offset) (lambda (offset) offset))]
        [(and (fx= size (fx+ n 2))
              (not (char? (document:token doc 0)))
              (eq? (document:token doc (fx- size 1)) 'close))
         (values (lambda (offset) (fx+ offset 1)) (lambda (offset) (fx+ offset 1)))]
        [else
         (let ([unit (document:unit characters)])
           (values (lambda (offset) (fx- (document:position doc (fx+ offset 1) unit) 1))
                   (lambda (offset) (document:position doc offset unit))))])))

  (define (text-length doc)
    (document:offset doc (document:length doc) (document:unit characters)))

  (define (moved position edit)
    (let ([start (car edit)] [removed (cadr edit)] [inserted (caddr edit)])
      (cond
        [(fx<= position start) position]
        [(fx>= position (fx+ start removed)) (fx+ position (fx- inserted removed))]
        [else start])))

  (define (clipped spans start end)
    (let ([acc '()])
      (vector-for-each
        (lambda (span)
          (let ([a (fxmax start (car span))] [b (fxmin end (cadr span))])
            (when (fx< a b)
              (set! acc (cons (if (and (fx= a (car span)) (fx= b (cadr span))) span (list a b (caddr span)))
                              acc)))))
        spans)
      (list->vector (reverse acc))))

  ;; The parts of old spans outside the range stay, as buffers:set-spans!
  ;; keeps them, so the record stays what the buffer holds.
  (define (splice! store start end new)
    (for-each
      (lambda (span)
        (let ([a (car span)] [e (cadr span)] [v (caddr span)])
          (when (fx< a start) (spans-add! store a start v))
          (when (fx> e end) (spans-add! store end e v))))
      (spans-take! store start end (lambda (a e v) (and (fx< a end) (fx> e start)))))
    (vector-for-each (lambda (span) (spans-add! store (car span) (cadr span) (caddr span))) new))

  (define (overlapping store start end)
    (list->vector (spans-overlapping store start end)))

  (define (moved-span a e edits)
    (if (null? edits)
        (values a e)
        (let ([edit (car edits)])
          (let-values ([(a e) (span-moved a e (car edit) (cadr edit) (caddr edit) #f #f #t)])
            (if a (moved-span a e (cdr edits)) (values #f #f))))))

  ;; Old is moved through edits as the record's store would move it. The
  ;; moved vector is never made, since it would copy every span after the
  ;; first edit.
  (define (difference old edits new)
    (let ([on (vector-length old)] [nn (vector-length new)])
      (define (same? k a e j)
        (let ([n (vector-ref new j)])
          (and (fx= a (car n)) (fx= e (cadr n)) (equal? (caddr (vector-ref old k)) (caddr n)))))
      (define (kept k)
        (let ([span (vector-ref old k)])
          (moved-span (car span) (cadr span) edits)))
      (let ([kept-count (let loop ([k 0] [c 0])
                          (if (fx= k on) c (loop (fx+ k 1) (let-values ([(a e) (kept k)]) (if a (fx+ c 1) c)))))])
        ;; The counts are of the spans that remain, as they would be in the
        ;; moved vector.
        (let-values ([(first first-start)
                      (let loop ([k 0] [j 0])
                        (if (fx= k on)
                            (values j #f)
                            (let-values ([(a e) (kept k)])
                              (cond
                                [(not a) (loop (fx+ k 1) j)]
                                [(and (fx< j nn) (same? k a e j)) (loop (fx+ k 1) (fx+ j 1))]
                                [else (values j a)]))))])
          (let-values ([(last last-end)
                        (let loop ([k (fx- on 1)] [j 0])
                          (let-values ([(a e) (if (fx< k 0) (values #f #f) (kept k))])
                            (cond
                              [(and (fx>= k 0) (not a)) (loop (fx- k 1) j)]
                              [(or (fx< k 0) (fx>= (fx+ first j) kept-count) (fx>= (fx+ first j) nn)) (values j e)]
                              [(same? k a e (fx- nn j 1)) (loop (fx- k 1) (fx+ j 1))]
                              [else (values j e)])))])
            (and (not (and (fx= first kept-count) (fx= first nn)))
                 (let ([starts (append (if (fx< first kept-count) (list first-start) '())
                                       (if (fx< first nn) (list (car (vector-ref new first))) '()))]
                       [ends (append (if (fx< first (fx- kept-count last)) (list last-end) '())
                                     (if (fx< first (fx- nn last)) (list (cadr (vector-ref new (fx- nn last 1)))) '()))])
                   (cons (apply fxmin starts) (apply fxmax ends)))))))))

  (define (hull a b)
    (cond
      [(not a) b]
      [(not b) a]
      [else (cons (fxmin (car a) (car b)) (fxmax (cdr a) (cdr b)))]))

  (define (ranges-moved ranges edit)
    (fold-right
      (lambda (r acc)
        (let ([a (moved (car r) edit)] [b (moved (cdr r) edit)])
          (if (fx< a b) (cons (cons a b) acc) acc)))
      '() ranges))

  (define (ranges-with ranges start end)
    (if (fx>= start end)
        ranges
        (let loop ([rs ranges] [start start] [end end] [before '()])
          (cond
            [(null? rs) (append (reverse before) (list (cons start end)))]
            [(fx< (cdar rs) start) (loop (cdr rs) start end (cons (car rs) before))]
            [(fx> (caar rs) end) (append (reverse before) (cons (cons start end) rs))]
            [else (loop (cdr rs) (fxmin start (caar rs)) (fxmax end (cdar rs)) before)]))))

  (define (ranges-without ranges start end)
    (fold-right
      (lambda (r acc)
        (let ([a (car r)] [b (cdr r)])
          (if (or (fx<= b start) (fx>= a end))
              (cons r acc)
              (let ([acc (if (fx> b end) (cons (cons end b) acc) acc)])
                (if (fx< a start) (cons (cons a start) acc) acc)))))
      '() ranges))

  (define (ranges-hull ranges start end)
    (fold-left
      (lambda (acc r)
        (let ([a (fxmax start (car r))] [b (fxmin end (cdr r))])
          (if (fx< a b) (hull acc (cons a b)) acc)))
      #f ranges))

  ;; The range widens to hold whole spans, since set-spans! keeps the part
  ;; of a span outside its range.
  (define (update index record range n size start-of end-of)
    (let* ([spans (if (vector? record)
                      (let loop ([k (fx- (vector-length record) 1)] [acc '()])
                        (if (fx< k 0)
                            acc
                            (loop (fx- k 1)
                                  (let ([s (vector-ref record k)])
                                    (if (and (fx< (car s) (cdr range)) (fx> (cadr s) (car range))) (cons s acc) acc)))))
                      (spans-overlapping record (car range) (cdr range)))]
           [start (fold-left (lambda (m s) (fxmin m (car s))) (car range) spans)]
           [end (fold-left (lambda (m s) (fxmax m (cadr s))) (cdr range) spans)])
      (list index
            (if (fx= start 0) 0 (start-of start))
            (if (fx= end n) size (end-of end))
            (map (lambda (s) (list (start-of (car s)) (end-of (cadr s)) (caddr s))) spans))))

  (define (answer-range answer n)
    (cond
      [(vector? answer) (values 0 n answer)]
      [(and (list? answer) (fx= (length answer) 3)
            (fixnum? (car answer)) (fixnum? (cadr answer)) (fx<= 0 (car answer) (cadr answer) n)
            (vector? (caddr answer)))
       (values (car answer) (cadr answer) (caddr answer))]
      [else (assertion-violation 'serve "not a layer's spans" answer)]))

  (define (serve input emit receive highlight)
    (let ([version (list-ref input 0)] [doc (list-ref input 1)] [given (list-ref input 2)]
          [faces? (list-ref input 3)] [faces-index (list-ref input 4)] [count (list-ref input 5)])
      (let ([records (make-vector count #f)] [held (make-vector count '())] [edited (make-vector count '())]
            [edits '()] [dirty? #t] [more? #f] [last-data #f] [data-version #f])
        (define (shown? i) (or faces? (not (eqv? i faces-index))))
        ;; A whole answer stays the vector it came as, holding the edits since,
        ;; until a range answer or a resend needs a store: filling one costs
        ;; every span, and a highlighter that answers whole answers whole
        ;; again after the edits.
        (define (store-of! i)
          (let ([record (vector-ref records i)])
            (if (vector? record)
                (let ([store (make-spans)])
                  (vector-for-each (lambda (span) (spans-add! store (car span) (cadr span) (caddr span))) record)
                  (for-each (lambda (edit) (spans-map! store (car edit) (cadr edit) (caddr edit) #f #f #t))
                            (reverse (vector-ref held i)))
                  (vector-set! held i '())
                  (vector-set! records i store)
                  store)
                record)))
        (define (current-record! i)
          (if (null? (vector-ref held i)) (vector-ref records i) (store-of! i)))
        (define (emit-updates! updates)
          (unless (null? updates)
            (emit (list 'spans version updates))))
        (define (whole-updates indices)
          (let ([n (text-length doc)])
            (let-values ([(start-of end-of) (position-mapping doc n)])
              (fold-right
                (lambda (i acc)
                  (let ([record (current-record! i)])
                    (if record (cons (update i record (cons 0 n) n (document:length doc) start-of end-of) acc) acc)))
                '() indices))))
        (define (answer! i answer n start-of end-of)
          (let-values ([(start end spans) (answer-range answer n)])
            (let* ([whole? (vector? answer)]
                   [record (if (and (not whole?) (vector-ref records i)) (store-of! i) (vector-ref records i))]
                   [new (if whole? spans (clipped spans start end))]
                   [changed (cond
                              [(not record) (difference '#() '() new)]
                              [(vector? record) (difference record (reverse (vector-ref held i)) new)]
                              [whole? (difference (list->vector (spans-all record)) '() new)]
                              [else (difference (clipped (overlapping record start end) start end) '() new)])]
                   [range (hull changed (ranges-hull (vector-ref edited i) start end))])
              (cond
                [whole? (vector-set! records i new) (vector-set! held i '())]
                [record (splice! record start end new)]
                [else
                 (let ([store (make-spans)])
                   (splice! store 0 n new)
                   (vector-set! records i store))])
              (vector-set! edited i (ranges-without (vector-ref edited i) start end))
              (and range (shown? i) (update i (vector-ref records i) range n (document:length doc) start-of end-of)))))
        (define (answered! layers data more)
          (unless (and (list? layers) (fx= (length layers) count))
            (assertion-violation 'serve "not a list of spans for each layer" layers))
          (let ([n (text-length doc)])
            (let-values ([(start-of end-of) (position-mapping doc n)])
              (let loop ([i 0] [layers layers] [updates '()])
                (if (null? layers)
                    (emit-updates! (reverse updates))
                    (let ([u (answer! i (car layers) n start-of end-of)])
                      (loop (fx+ i 1) (cdr layers) (if u (cons u updates) updates)))))))
          ;; Data equal to the last holds positions of this version too, so
          ;; the version is sent alone.
          (when data
            (cond
              [(not (equal? data last-data)) (emit (list 'data version data))]
              [(not (eqv? version data-version)) (emit (cons 'data-version version))])
            (set! data-version version))
          (set! last-data data)
          (set! more? (and more #t)))
        (define (run!)
          (let ([since (reverse edits)])
            (set! edits '())
            (set! dirty? #f)
            (call-with-values (lambda () (highlight doc given since))
              (case-lambda
                [(layers data) (answered! layers data #f)]
                [(layers data more) (answered! layers data more)]))))
        (define (take! message)
          (case (car message)
            [(edit)
             (let* ([start (list-ref message 2)] [inserted (list-ref message 4)]
                    [edit (list start (list-ref message 3) inserted)])
               (set! version (cadr message))
               (set! doc (list-tail message 5))
               (set! edits (cons edit edits))
               (do ([i 0 (fx+ i 1)]) ((fx= i count))
                 ;; The record's spans take no text inserted at their
                 ;; edges, unlike a sticky layer's, since the edited range
                 ;; is always sent again and so the difference never
                 ;; reaches the buffer.
                 (let ([record (vector-ref records i)])
                   (cond
                     [(vector? record) (vector-set! held i (cons edit (vector-ref held i)))]
                     [record (spans-map! record start (list-ref message 3) inserted #f #f #t)]))
                 (vector-set! edited i (ranges-with (ranges-moved (vector-ref edited i) edit)
                                                    start (fx+ start inserted))))
               (set! dirty? #t))]
            [(input)
             (set! given (cdr message))
             (set! dirty? #t)]
            [(faces)
             (set! faces? (cdr message))
             (when (and faces? faces-index)
               (emit-updates! (whole-updates (list faces-index))))]
            [(resend) (emit-updates! (whole-updates (filter shown? (iota count))))]))
        (let loop ()
          (when (or dirty? more?) (run!))
          (unless more? (take! (receive)))
          (let drain ()
            (let ([message (receive 0)])
              (unless (eof-object? message)
                (take! message)
                (drain))))
          (loop))))))
