(import (tuna) (test) (test-runner) (options) (ask) (commands) (profiler) (profiler recording) (profiler-commands))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (take-said!) (let ([s (reverse said)]) (set! said '()) s))

(define asked #f)

(define (start-picking label)
  (options:set! ask:choice-reader
    (lambda (question choices)
      (set! asked (cons question (map car choices)))
      (cdr (assoc label choices))))
  (commands:run profiler-commands:profiler-start))

(test "profiler-start records the timeline, samples or both, and profiler-stop says what the recording kept"
  (start-picking "timeline")
  (check (profiler:recording?))
  (test-runner:wait-for-batch)
  (profiler-commands:profiler-stop)
  (check (not (profiler:recording?)))
  (let ([batches (length (filter (lambda (t) (eq? (timing-kind t) 'batch)) (vector->list (recording-timings (profiler:recording)))))])
    (check (> batches 0))
    (check-equal? (list (format "Recorded ~a batches and 0 samples" batches)) (take-said!)))
  (start-picking "both")
  (check-raises (test-runner:raised-with 'profiler:start! "the timeline is recording") (profiler:start!))
  (check-raises (test-runner:raised-with 'profiler:start-sampling! "samples are being taken") (profiler:start-sampling!))
  (profiler-commands:profiler-stop)
  (take-said!)
  (profiler-commands:profiler-stop)
  (check-equal? '("Nothing is recording") (take-said!)))

(test "profiler-start asks what to record"
  (start-picking "samples")
  (check (profiler:recording?))
  (profiler-commands:profiler-reset)
  (check (not (profiler:recording?)))
  (check (not (profiler:recording)))
  (check-equal? '("Record: " "timeline" "samples" "both") asked))
