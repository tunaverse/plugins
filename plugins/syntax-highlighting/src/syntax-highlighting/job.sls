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
        (let-values ([(first first-start first-old)
                      (let loop ([k 0] [j 0])
                        (if (fx= k on)
                            (values j #f k)
                            (let-values ([(a e) (kept k)])
                              (cond
                                [(not a) (loop (fx+ k 1) j)]
                                [(and (fx< j nn) (same? k a e j)) (loop (fx+ k 1) (fx+ j 1))]
                                [else (values j a k)]))))])
          (let-values ([(last last-old)
                        (let loop ([k (fx- on 1)] [j 0])
                          (let-values ([(a e) (if (fx< k 0) (values #f #f) (kept k))])
                            (cond
                              [(and (fx>= k 0) (not a)) (loop (fx- k 1) j)]
                              [(or (fx< k 0) (fx>= (fx+ first j) kept-count) (fx>= (fx+ first j) nn)) (values j k)]
                              [(same? k a e (fx- nn j 1)) (loop (fx- k 1) (fx+ j 1))]
                              [else (values j k)])))])
            (and (not (and (fx= first kept-count) (fx= first nn)))
                 (let ([starts (append (if (fx< first kept-count) (list first-start) '())
                                       (if (fx< first nn) (list (car (vector-ref new first))) '()))]
                       ;; A span can hold later ones, and one that goes
                       ;; has to go whole.
                       [ends (append (if (fx< first (fx- kept-count last))
                                         (list (let loop ([k first-old] [m 0])
                                                 (if (fx> k last-old)
                                                     m
                                                     (loop (fx+ k 1) (let-values ([(a e) (kept k)]) (if a (fxmax m e) m))))))
                                         '())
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

  (define (record-overlapping record start end)
    (if (vector? record)
        (let loop ([k (fx- (vector-length record) 1)] [acc '()])
          (if (fx< k 0)
              acc
              (loop (fx- k 1)
                    (let ([s (vector-ref record k)])
                      (if (and (fx< (car s) end) (fx> (cadr s) start)) (cons s acc) acc)))))
        (spans-overlapping record start end)))

  ;; The range widens to hold whole spans, since set-spans! keeps the part
  ;; of a span outside its range; and widens again for the spans a longer
  ;; one it took in holds, or set-spans! would take those out.
  (define (update index record range n size start-of end-of)
    (let widen ([from (car range)] [to (cdr range)])
      (let* ([spans (record-overlapping record from to)]
             [start (fold-left (lambda (m s) (fxmin m (car s))) from spans)]
             [end (fold-left (lambda (m s) (fxmax m (cadr s))) to spans)])
        (if (and (fx= start from) (fx= end to))
            (list index
                  (if (fx= start 0) 0 (start-of start))
                  (if (fx= end n) size (end-of end))
                  (map (lambda (s) (list (start-of (car s)) (end-of (cadr s)) (caddr s))) spans))
            (widen start end)))))

  (define (answer-range answer n)
    (cond
      [(vector? answer) (values 0 n answer)]
      [(and (list? answer) (fx= (length answer) 3)
            (fixnum? (car answer)) (fixnum? (cadr answer)) (fx<= 0 (car answer) (cadr answer) n)
            (vector? (caddr answer)))
       (values (car answer) (cadr answer) (caddr answer))]
      [else (assertion-violation 'serve "not a layer's spans" answer)]))

  ;; Only for ranges sorted and apart.
  (define (outside span ranges)
    (let loop ([a (car span)] [ranges ranges] [acc '()])
      (cond
        [(or (null? ranges) (fx<= (cadr span) (caar ranges)))
         (reverse (if (fx< a (cadr span)) (cons (list a (cadr span) (caddr span)) acc) acc))]
        [(fx<= (cdar ranges) a) (loop a (cdr ranges) acc)]
        [else
         (loop (fxmax a (cdar ranges)) (cdr ranges)
               (if (fx< a (caar ranges)) (cons (list a (caar ranges) (caddr span)) acc) acc))])))

  (define (with-base value base)
    (cond
      [(not base) value]
      [(assq 'face value)
       => (lambda (entry)
            (let ([faces (cdr entry)])
              (cons (cons 'face (append (if (list? faces) faces (list faces)) (list base)))
                    (remq entry value))))]
      [else (cons (cons 'face base) value)]))

  (define (serve input emit receive make-highlight)
    (unless (procedure? make-highlight)
      (assertion-violation 'serve "not a procedure" make-highlight))
    (case (and (pair? input) (car input))
      [(buffer) (serve-buffer (cdr input) emit receive (make-highlight))]
      [(embedded) (serve-embedded (cdr input) emit receive make-highlight)]
      [else (assertion-violation 'serve "not a highlighting job's input" input)]))

  (define (serve-buffer input emit receive highlight)
    (let ([version (list-ref input 0)] [doc (list-ref input 1)] [given (list-ref input 2)]
          [faces? (list-ref input 3)] [faces-index (list-ref input 4)] [embedded-index (list-ref input 5)]
          [count (list-ref input 6)])
      (let ([records (make-vector count #f)] [held (make-vector count '())] [edited (make-vector count '())]
            [edits '()] [dirty? #t] [more? #f] [last-data #f] [data-version #f]
            [answered '()] [guest-spans (make-spans)] [sent? #f])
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
            (set! sent? #t)
            (emit (list 'spans version updates))))
        (define (base-at position)
          (let ([record (and embedded-index (current-record! embedded-index))])
            (and record
                 (exists (lambda (span) (let ([base (assq 'base (caddr span))]) (and base (cdr base))))
                         (record-overlapping record position (fx+ position 1))))))
        ;; Each range an embedded highlighter answered shows its spans over
        ;; the range's base face, and the host's spans everywhere else. The
        ;; range widens to whole spans and whole answered ranges, since
        ;; set-spans! keeps the part of a span outside its range.
        (define (composite range n size start-of end-of)
          (let ([record (current-record! faces-index)])
            (let widen ([a (car range)] [b (cdr range)])
              (let* ([own (if record (record-overlapping record a b) '())]
                     [a* (fold-left (lambda (m s) (fxmin m (car s))) a own)]
                     [b* (fold-left (lambda (m s) (fxmax m (cadr s))) b own)]
                     [inside (filter (lambda (r) (and (fx< (car r) b*) (fx> (cdr r) a*))) answered)]
                     [a* (fold-left (lambda (m r) (fxmin m (car r))) a* inside)]
                     [b* (fold-left (lambda (m r) (fxmax m (cdr r))) b* inside)])
                (if (not (and (fx= a a*) (fx= b b*)))
                    (widen a* b*)
                    (let* ([kept (apply append (map (lambda (s) (outside s inside)) own))]
                           [laid (apply append
                                   (map (lambda (r)
                                          (let* ([base (base-at (car r))]
                                                 [spans (map (lambda (s)
                                                               (list (fxmax (car s) (car r)) (fxmin (cadr s) (cdr r))
                                                                     (with-base (caddr s) base)))
                                                             (spans-overlapping guest-spans (car r) (cdr r)))]
                                                 [gaps (if base
                                                           (outside (list (car r) (cdr r) (list (cons 'face base)))
                                                                    (map (lambda (s) (cons (car s) (cadr s))) spans))
                                                           '())])
                                            (append spans gaps)))
                                        inside))]
                           [all (list-sort (lambda (x y) (fx< (car x) (car y)))
                                  (filter (lambda (s) (fx< (car s) (cadr s))) (append kept laid)))])
                      (list faces-index
                            (if (fx= a 0) 0 (start-of a))
                            (if (fx= b n) size (end-of b))
                            (map (lambda (s) (list (start-of (car s)) (end-of (cadr s)) (caddr s))) all))))))))
        (define (emission i record range n start-of end-of)
          (if (and (eqv? i faces-index) (pair? answered))
              (composite range n (document:length doc) start-of end-of)
              (update i record range n (document:length doc) start-of end-of)))
        (define (whole-updates indices)
          (let ([n (text-length doc)])
            (let-values ([(start-of end-of) (position-mapping doc n)])
              (fold-right
                (lambda (i acc)
                  (let ([record (current-record! i)])
                    (if record (cons (emission i record (cons 0 n) n start-of end-of) acc) acc)))
                '() indices))))
        ;; A range that holds nodes and no text starts after them and ends
        ;; before, since each of its ends keeps to the text beside it.
        (define (range-updates! start end)
          (when (and (fx< start end) faces-index (shown? faces-index) (vector-ref records faces-index))
            (let ([n (text-length doc)])
              (let-values ([(start-of end-of) (position-mapping doc n)])
                (emit-updates!
                  (list (emission faces-index (current-record! faces-index) (cons start end) n start-of end-of)))))))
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
              (and range (shown? i) (emission i (vector-ref records i) range n start-of end-of)))))
        (define (answered! layers data more)
          (unless (and (list? layers) (fx= (length layers) count))
            (assertion-violation 'serve "not a list of spans for each layer" layers))
          (set! sent? #f)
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
              [(not (equal? data last-data)) (set! sent? #t) (emit (list 'data version data))]
              [(not (eqv? version data-version)) (set! sent? #t) (emit (cons 'data-version version))])
            (set! data-version version))
          ;; The embedded ranges are read on the main thread only once they
          ;; are known current, which a run that sent nothing must say.
          (when (and embedded-index (not sent?))
            (emit (cons 'answered version)))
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
               (unless (null? answered)
                 (spans-map! guest-spans start (list-ref message 3) inserted #f #f #t)
                 (set! answered (ranges-moved answered edit)))
               (set! dirty? #t))]
            [(input)
             (set! given (cdr message))
             (set! dirty? #t)]
            [(faces)
             (set! faces? (cdr message))
             (when (and faces? faces-index)
               (emit-updates! (whole-updates (list faces-index))))]
            [(resend) (emit-updates! (whole-updates (filter shown? (iota count))))]
            ;; An embedded highlighter's spans change only the composite, so
            ;; they are laid without running the highlighter again.
            [(embedded)
             (let ([ranges (list-ref message 1)])
               (for-each (lambda (r) (splice! guest-spans (car r) (cdr r) '#())) ranges)
               (vector-for-each (lambda (x) (spans-add! guest-spans (car x) (cadr x) (caddr x))) (list-ref message 2))
               (for-each (lambda (r) (set! answered (ranges-with answered (car r) (cdr r)))) ranges)
               (range-updates! (caar ranges) (cdar (last-pair ranges))))]
            [(plain)
             (let ([start (list-ref message 1)] [end (list-ref message 2)])
               (splice! guest-spans start end '#())
               (set! answered (ranges-without answered start end))
               (range-updates! start end))]))
        (let loop ()
          (when (or dirty? more?) (run!))
          (unless more? (take! (receive)))
          (let drain ()
            (let ([message (receive 0)])
              (unless (eof-object? message)
                (take! message)
                (drain))))
          (loop)))))

  (define-record-type document-state
    (sealed #t)
    (fields highlight (mutable doc) (mutable version) (mutable given) (mutable edits) (mutable dirty?) (mutable more?)
            (mutable last-data)))

  ;; Answers go undiffed and for faces alone, since the host's job
  ;; compares them with what it holds.
  (define (serve-embedded input emit receive make-highlight)
    (let ([faces-index (list-ref input 0)] [count (list-ref input 1)] [documents (make-eqv-hashtable)])
      (define (busy? d) (or (document-state-dirty? d) (document-state-more? d)))
      (define (answered! id d layers data more)
        (unless (and (list? layers) (fx= (length layers) count))
          (assertion-violation 'serve "not a list of spans for each layer" layers))
        (let* ([doc (document-state-doc d)] [n (text-length doc)] [version (document-state-version d)])
          (let-values ([(start end spans) (answer-range (list-ref layers faces-index) n)]
                       [(start-of end-of) (position-mapping doc n)])
            (when (fx< start end)
              (emit (list 'answer id version
                          (if (fx= start 0) 0 (start-of start))
                          (if (fx= end n) (document:length doc) (end-of end))
                          (vector-map (lambda (s) (list (start-of (car s)) (end-of (cadr s)) (caddr s)))
                                      (clipped spans start end))))))
          (when (and data (not (equal? data (document-state-last-data d))))
            (emit (list 'data id version data)))
          (document-state-last-data-set! d data)
          (document-state-more?-set! d (and more #t))))
      (define (run! id d)
        (let ([since (reverse (document-state-edits d))])
          (document-state-edits-set! d '())
          (document-state-dirty?-set! d #f)
          (call-with-values (lambda () ((document-state-highlight d) (document-state-doc d) (document-state-given d) since))
            (case-lambda
              [(layers data) (answered! id d layers data #f)]
              [(layers data more) (answered! id d layers data more)]))))
      (define (take! message)
        (case (car message)
          [(open)
           (hashtable-set! documents (list-ref message 1)
             (make-document-state (make-highlight) (list-ref message 3) (list-ref message 2) (list-ref message 4)
                                  '() #t #f #f))]
          [(edit)
           (let ([d (hashtable-ref documents (list-ref message 1) #f)])
             (when d
               (document-state-version-set! d (list-ref message 2))
               (document-state-doc-set! d (list-tail message 6))
               (document-state-edits-set! d (cons (list (list-ref message 3) (list-ref message 4) (list-ref message 5))
                                                  (document-state-edits d)))
               (document-state-dirty?-set! d #t)))]
          [(input)
           (let ([d (hashtable-ref documents (cadr message) #f)])
             (when d
               (document-state-given-set! d (cddr message))
               (document-state-dirty?-set! d #t)))]
          [(close) (hashtable-delete! documents (cadr message))]))
      (let loop ()
        (let-values ([(ids ds) (hashtable-entries documents)])
          (let ([busy (filter (lambda (k) (busy? (vector-ref ds k))) (iota (vector-length ds)))])
            (for-each (lambda (k) (run! (vector-ref ids k) (vector-ref ds k))) busy)
            (unless (exists (lambda (k) (busy? (vector-ref ds k))) (iota (vector-length ds)))
              (take! (receive)))))
        (let drain ()
          (let ([message (receive 0)])
            (unless (eof-object? message)
              (take! message)
              (drain))))
        (loop)))))
