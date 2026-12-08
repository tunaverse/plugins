(library (profiler recording)
  (export
    make-recording recording? recording-started recording-duration recording-settings recording-tracks
    recording-first-id recording-timings recording-samples recording-totals recording-unseen
    make-track track-id track-name
    make-timing timing-id timing-parent timing-track timing-kind timing-name timing-source timing-owner
    timing-runs timing-facts
    make-run run-batch run-start run-end run-allocated run-collections run-collection-time
    make-sample sample-at sample-weight sample-owner sample-timing sample-frames
    recording-timing recording-children timing-duration timing-runs-in timing-self-time timing-fact
    run-duration write-recording read-recording)
  (import (chezscheme))

  ;; A recording is plain data, so it crosses to a job, is written with
  ;; write and read back with read; views read it only through these
  ;; accessors, so a field added later breaks no view.
  (define-syntax define-plain
    (syntax-rules ()
      [(_ tag make predicate (field accessor) ...)
       (begin
         (define (make field ...) (vector 'tag field ...))
         (define (predicate v)
           (and (vector? v) (fx= (vector-length v) (fx+ 1 (length '(field ...)))) (eq? (vector-ref v 0) 'tag)))
         (define-plain-accessors predicate 1 accessor ...))]))

  (define-syntax define-plain-accessors
    (lambda (x)
      (syntax-case x ()
        [(_ predicate i) #'(begin)]
        [(_ predicate i accessor rest ...)
         (with-syntax ([next (fx+ 1 (syntax->datum #'i))])
           #'(begin
               (define (accessor v)
                 (unless (predicate v) (assertion-violation 'accessor "not the right kind of recording value" v))
                 (vector-ref v i))
               (define-plain-accessors predicate next rest ...)))])))

  (define-plain recording make-recording recording?
    (started recording-started) (duration recording-duration) (settings recording-settings)
    (tracks recording-tracks) (first-id recording-first-id) (timings recording-timings)
    (samples recording-samples) (totals recording-totals) (unseen recording-unseen))

  (define-plain track make-track track?
    (id track-id) (name track-name))

  (define-plain timing make-timing timing?
    (id timing-id) (parent timing-parent) (track timing-track) (kind timing-kind) (name timing-name)
    (source timing-source) (owner timing-owner) (runs timing-runs) (facts timing-facts))

  (define-plain run make-run run?
    (batch run-batch) (start run-start) (end run-end) (allocated run-allocated)
    (collections run-collections) (collection-time run-collection-time))

  (define-plain sample make-sample sample?
    (at sample-at) (weight sample-weight) (owner sample-owner) (timing sample-timing) (frames sample-frames))

  (define (recording-timing r id)
    (let ([i (and (integer? id) (- id (recording-first-id r)))] [ts (recording-timings r)])
      (and i (>= i 0) (< i (vector-length ts)) (vector-ref ts i))))

  ;; A view asks for children once per timing it draws, so the table is
  ;; made once per recording.
  (define children-tables (make-weak-eq-hashtable))

  (define (recording-children r)
    (or (eq-hashtable-ref children-tables r #f)
        (let ([table (make-eqv-hashtable)])
          (vector-for-each
            (lambda (t)
              (let ([p (timing-parent t)])
                (when p (hashtable-update! table p (lambda (ids) (cons (timing-id t) ids)) '()))))
            (recording-timings r))
          (vector-for-each
            (lambda (key) (hashtable-update! table key reverse '()))
            (hashtable-keys table))
          (eq-hashtable-set! children-tables r table)
          table)))

  (define (run-duration run)
    (if (run-end run) (- (run-end run) (run-start run)) 0))

  (define (timing-duration t)
    (fold-left (lambda (sum run) (+ sum (run-duration run))) 0 (timing-runs t)))

  (define (timing-runs-in t batch)
    (filter (lambda (run) (eqv? (run-batch run) batch)) (timing-runs t)))

  (define (inside? inner outer)
    (and (run-end inner) (run-end outer)
         (>= (run-start inner) (run-start outer))
         (<= (run-end inner) (run-end outer))))

  (define (timing-self-time r t batch)
    (let ([runs (if batch (timing-runs-in t batch) (timing-runs t))]
          [children (map (lambda (id) (recording-timing r id))
                         (hashtable-ref (recording-children r) (timing-id t) '()))])
      (fold-left
        (lambda (sum run)
          (- (+ sum (run-duration run))
             (fold-left
               (lambda (inner child)
                 (if child
                     (fold-left (lambda (s c) (if (inside? c run) (+ s (run-duration c)) s)) inner (timing-runs child))
                     inner))
               0 children)))
        0 runs)))

  (define (timing-fact t key default)
    (let ([p (assq key (timing-facts t))])
      (if p (cdr p) default)))

  (define (write-recording r port)
    (unless (recording? r) (assertion-violation 'write-recording "not a recording" r))
    (parameterize ([print-graph #f] [print-length #f] [print-level #f] [print-radix 10]
                   [print-gensym #f] [print-vector-length #f] [print-precision #f])
      (write r port)
      (newline port)))

  (define (read-recording port)
    (let ([r (read port)])
      (unless (recording? r) (assertion-violation 'read-recording "not a recording" r))
      r)))
