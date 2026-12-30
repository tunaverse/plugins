#!tuna
(plugin profiler-commands)
(import (profiler) (profiler recording) (commands) (ask) (tables))

(define (%start-both!)
  (profiler:start!)
  (profiler:start-sampling!))

(define (%read-start)
  (if (commands:prefix-argument)
      (ask:choice "Record: "
        (list (cons "timeline" profiler:start!) (cons "samples" profiler:start-sampling!) (cons "both" %start-both!)))
      %start-both!))

(commands:define-command (profiler-start [start (%read-start)])
  "Starts recording what START starts. Interactively it starts both the timeline of batches, tasks and timings and samples of the main thread's stacks; with a prefix argument it asks for the timeline, samples or both. Allocation and collection figures taken while samples are taken include the sampling's cost."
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

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list profiler-reset profiler-start profiler-stop))
