#!tuna
(import (profiler) (profiler recording) (commands) (ask))

(define (%start-both!)
  (profiler:start!)
  (profiler:start-sampling!))

(define (%read-start)
  (ask:choice "Record: "
    (list (cons "timeline" profiler:start!) (cons "samples" profiler:start-sampling!) (cons "both" %start-both!))))

(commands:define-command (profiler-start [start (%read-start)])
  "Starts recording what START starts: the timeline of batches, tasks and timings; samples of the main thread's stacks; or both. Allocation figures taken while samples are taken are disturbed by the sampling."
  (unless (procedure? start) (assertion-violation 'profiler-start "not a procedure" start))
  (start))

(commands:define-command (profiler-stop)
  "Stops recording and says how many batches and samples the recording kept."
  (if (profiler:recording?)
      (begin
        (profiler:stop!)
        (let ([r (profiler:recording)])
          (ask:message
            (format "Recorded ~a batches and ~a samples"
              (length (filter (lambda (t) (eq? (timing-kind t) 'batch)) (vector->list (recording-timings r))))
              (length (recording-samples r))))))
      (ask:message "Nothing is recording")))

(commands:define-command (profiler-reset)
  "Stops recording and discards the recording."
  (profiler:reset!))
