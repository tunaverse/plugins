#!tuna
(plugin (buffers-test edits))
(import (test) (property) (test-runner) (buffers) (document))

(define (killed-after-case b)
  (after-case (lambda () (buffers:kill! b)))
  b)

(define (check-edits fragments pieces open text-of first-and-last-place replace! questions wait-ms)
  (check-property ([text (mapped (lambda (parts) (apply string-append parts))
                                 (list-of (one-of (element-of pieces) (element-of fragments)) 0 20))])
    (let ([edited (open text)])
      (define (place) (call-with-values (lambda () (first-and-last-place edited)) integer-in))
      (define (replace-some! at size piece)
        (let-values ([(first last) (first-and-last-place edited)])
          (replace! edited at (fxmin last (fx+ at size)) piece)))
      (define (compare! question at)
        (let ([fresh (open (text-of edited))] [late (+ (real-time) wait-ms)] [expected #f] [actual #f])
          (test-runner:wait-until
            (lambda ()
              (set! expected (question fresh at))
              (set! actual (question edited at))
              (or (equal? expected actual) (>= (real-time) late))))
          ;; Shrinking has 10 s, which waiting this long for each failing
          ;; candidate would use up.
          (unless (equal? expected actual) (set! wait-ms (min wait-ms 200)))
          (check-equal? expected actual)))
      (do-steps 30
        [(insert [at (place)] [piece (element-of pieces)])
         (replace! edited at at piece)]
        [(delete [at (place)] [size (integer-in 1 8)])
         (replace-some! at size "")]
        [(replace [at (place)] [size (integer-in 1 8)] [piece (element-of pieces)])
         (replace-some! at size piece)]
        [(compare [question (element-of questions)] [at (place)])
         (compare! question at)])
      ;; Half the cases end with an edit no step has asked about.
      (let ([at (draw (place))])
        (for-each (lambda (question) (compare! question at)) questions)))))

(define check-buffer-edits
  (case-lambda
    [(fragments pieces open questions) (check-buffer-edits fragments pieces open questions 0)]
    [(fragments pieces open questions wait-ms)
     (check-edits fragments pieces
       (lambda (text) (killed-after-case (open text)))
       (lambda (b) (document:text (buffers:document b)))
       (lambda (b) (values 1 (fx- (document:length (buffers:document b)) 1)))
       buffers:replace! questions wait-ms)]))
