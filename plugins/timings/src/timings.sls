#!tuna
(plugin timings)

(define-record-type (timing %make-timing timing?)
  (nongenerative)
  (sealed #t)
  (fields name source owner))

(define (observed?)
  "Returns #f. Something that observes timings, such as a profiler, advises it to answer #t where it observes them."
  #f)

(define (opened timing)
  "Called with a timing when its body is first entered. Does nothing; an observer advises it."
  (void))

(define (entered timing)
  "Called with a timing each time its body is entered again, after a pause. Does nothing; an observer advises it."
  (void))

(define (left timing returned?)
  "Called with a timing each time its body is left, returned? true when the body returned. Does nothing; an observer advises it."
  (void))

(define (noted key value)
  "Called with each note's key and value while timings are observed. Does nothing; an observer advises it."
  (void))

(define (%timed name source body)
  (let ([t (%make-timing name source (current-owner))] [first? #t] [returned? #f])
    (dynamic-wind
      (lambda ()
        (cond
          [first? (set! first? #f) (opened t)]
          [else (entered t)]))
      (lambda ()
        (call-with-values body
          (case-lambda
            [(v) (set! returned? #t) v]
            [vs (set! returned? #t) (apply values vs)])))
      (lambda () (left t returned?)))))

;; The body is written in both branches, not put in one thunk called from
;; either: a thunk closes over the body's free variables, which allocates
;; on every call even when nothing observes.
(define-syntax with
  (lambda (x)
    (define (source-text form)
      (let ([a (syntax->annotation form)])
        (and a
             (let ([src (annotation-source a)])
               (call-with-values
                 (lambda () (locate-source-object-source src #t #t))
                 (case-lambda
                   [(path line char) (format "~a:~a" path line)]
                   [() #f]))))))
    (syntax-case x ()
      [(_ name-expr body1 body2 ...)
       (with-syntax ([source (source-text x)])
         #'(if (observed?)
               (%timed name-expr source (lambda () body1 body2 ...))
               (let () body1 body2 ...)))]
      [_ (syntax-violation 'timings:with "expected (timings:with name-expr body ...+)" x)])))

(define-syntax note
  (lambda (x)
    (syntax-case x ()
      [(_ key-expr value-expr)
       #'(when (observed?) (noted key-expr value-expr))]
      [_ (syntax-violation 'timings:note "expected (timings:note key-expr value-expr)" x)])))
