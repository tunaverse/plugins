#!tuna
(import (tuna) (test) (test-runner) (timings) (timings-test))

(define (allocated) (+ (bytes-allocated) (bytes-deallocated)))

(define (timed-sum v i) (timings:with (error 'name "evaluated") (fx+ (vector-ref v 0) i)))
(define (noting v i) (timings:note (error 'key "evaluated") (error 'value "evaluated")) (fx+ (vector-ref v 0) i))

(define (allocated-by f n)
  (let ([v (vector 1)])
    (f v 0)
    (let ([before (allocated)])
      (do ([i 0 (fx+ i 1)]) ((fx= i n)) (f v i))
      (- (allocated) before))))

(define calls '())
(define (log! . call) (set! calls (cons call calls)))
(define (take-calls!) (let ([c (reverse calls)]) (set! calls '()) c))

(define (logging-advice name)
  (lambda (next . arguments)
    (apply log! name (map (lambda (a) (if (timings:timing? a) (timings:timing-name a) a)) arguments))
    (apply next arguments)))

(define observers
  (list (cons timings:opened (logging-advice 'opened))
        (cons timings:entered (logging-advice 'entered))
        (cons timings:left (logging-advice 'left))
        (cons timings:noted (logging-advice 'noted))
        (cons timings:observed? (lambda (next) #t))))

(define (observing thunk)
  (for-each (lambda (o) (advice-add! (car o) (cdr o))) observers)
  (thunk)
  (for-each (lambda (o) (advice-remove! (car o) (cdr o))) observers)
  (take-calls!))

(define (in-task thunk) (test-runner:join (spawn-task (lambda (restore) (thunk)))))

(test "off, a timing form evaluates only its body, through one call of timings:observed?, and allocates nothing"
  (let ([checks 0])
    (define (count next) (set! checks (+ checks 1)) (next))
    (advice-add! timings:observed? count)
    (check-equal? 8 (timed-sum (vector 3) 5))
    (check-equal? 8 (noting (vector 3) 5))
    (advice-remove! timings:observed? count)
    (check-equal? 2 checks))
  (check-equal? 0 (allocated-by timed-sum 1000000))
  (check-equal? 0 (allocated-by noting 1000000)))

(test "off, a timing form returns every value of its body and keeps its definitions"
  (let-values ([(a b) (timings:with "two" (define x 1) (values x 2))])
    (check-equal? '(1 2) (list a b))))

(test "observed, a timing is opened, then left as returned, with its name and owner"
  (let ([seen #f])
    (define (keep next t) (set! seen t) (next t))
    (advice-add! timings:opened keep)
    (check-equal?
      '((opened "sum") (noted lines 3) (left "sum" #t))
      (observing
        (lambda ()
          (check-equal? 3 (call-as-owner '(summer) (lambda () (timings:with "sum" (timings:note 'lines 3) (+ 1 2))))))))
    (advice-remove! timings:opened keep)
    (check-equal? '(summer) (timings:timing-owner seen))))

(test "a timing's source is the file and line of its form"
  (let ([seen #f])
    (define (keep next t) (set! seen t) (next t))
    (advice-add! timings:opened keep)
    (observing (lambda () (check-equal? 3 (timings-test:summed))))
    (advice-remove! timings:opened keep)
    (let* ([source (timings:timing-source seen)] [end "/timings-test.sls:5"]
           [n (string-length source)] [m (string-length end)])
      (check (and (> n m) (string=? end (substring source (- n m) n)))))))

(test "a timing whose body pauses is left at the pause and entered again at the resume"
  (check-equal?
    '((opened "wait") (left "wait" #f) (entered "wait") (left "wait" #t))
    (observing
      (lambda ()
        (check-equal? 'woke
          (in-task
            (lambda ()
              (timings:with "wait"
                (suspend (lambda (resume) (spawn-task (lambda (restore) (resume (lambda () 'woke))))))))))))))

(test "a timing whose body raises is left without returning, and the raise goes on"
  (check-equal?
    '((opened "fails") (left "fails" #f))
    (observing
      (lambda ()
        (check-raises (test-runner:raised-with 'body "failed")
          (timings:with "fails" (error 'body "failed")))))))

(test "timings nest by calling a procedure that opens the next"
  (define (inner) (timings:with 'inner 1))
  (check-equal?
    '((opened "outer") (opened inner) (left inner #t) (left "outer" #t))
    (observing (lambda () (timings:with "outer" (inner))))))
