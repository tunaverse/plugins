#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (commands) (profiler) (profiler recording) (profiler-commands))

(define said '())
(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (take-said!) (let ([s (reverse said)]) (set! said '()) s))

(define asked #f)

(define (batches-recorded)
  (length (filter (lambda (t) (eq? (timing-kind t) 'batch)) (vector->list (recording-timings (profiler:recording))))))

(define picked #f)

(options:set! ask:choice-reader
  (lambda (question choices)
    (set! asked (cons question (map car choices)))
    (cdr (assoc picked choices))))

(define (start-picking label)
  (set! picked label)
  (parameterize ([commands:prefix-argument '(4)])
    (commands:run profiler-commands:profiler-start)))

(test "profiler-start records the timeline and samples together without asking, and profiler-stop says what the recording kept"
  (commands:run profiler-commands:profiler-start)
  (check (not asked))
  (check-raises (test-runner:raised-with 'profiler:start! "the timeline is recording") (profiler:start!))
  (check-raises (test-runner:raised-with 'profiler:start-sampling! "samples are being taken") (profiler:start-sampling!))
  (test-runner:wait-for-batch)
  (profiler-commands:profiler-stop)
  (check (not (profiler:recording?)))
  (check (> (batches-recorded) 0))
  (check-equal? (list (format "Recorded ~a batches and ~a samples" (batches-recorded) (length (recording-samples (profiler:recording)))))
    (take-said!))
  (profiler-commands:profiler-stop)
  (check-equal? '("Nothing is recording") (take-said!)))

(test "with a prefix argument, profiler-start asks whether to record the timeline, samples or both"
  (start-picking "timeline")
  (check-equal? '("Record: " "timeline" "samples" "both") asked)
  (test-runner:wait-for-batch)
  (profiler-commands:profiler-stop)
  (check-equal? (list (format "Recorded ~a batches and 0 samples" (batches-recorded))) (take-said!))
  (start-picking "samples")
  (check (profiler:recording?))
  (check-raises (test-runner:raised-with 'profiler:start-sampling! "samples are being taken") (profiler:start-sampling!))
  (profiler-commands:profiler-reset)
  (check (not (profiler:recording?)))
  (check (not (profiler:recording))))
