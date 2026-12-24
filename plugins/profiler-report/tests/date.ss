#!tuna
(import (tuna) (test) (profiler recording) (profiler-report))

;; The pinned dates fall on this zone's daylight-saving days.
(putenv "TZ" "America/New_York")

(define (started-at seconds)
  (make-recording seconds 60000000 '() (list (make-track 0 "main")) 10 (vector) '()
    '((allocated . 0) (collections . 0) (collection-time . 0) (own-allocation . 0) (dropped-batches . 0)
      (sampled-collection-time . 0))
    '()))

(define (first-line text)
  (let loop ([i 0])
    (if (or (= i (string-length text)) (char=? (string-ref text i) #\newline)) (substring text 0 i) (loop (+ i 1)))))

(test "the report gives when the recording started in the local zone, to the second, across daylight-saving days and a new year"
  (check-equal?
    (map (lambda (date) (string-append "Profile " date ", 0.060 s; 0 batches; 0 jobs; 0 samples; the profiler's own allocation 0.00 MB, left out of every figure"))
         '("2026-03-08 01:59:59" "2026-03-08 03:00:00" "2026-11-01 01:30:00" "2026-11-01 01:30:00" "2026-12-31 23:59:59" "2027-01-01 00:00:00"))
    (map (lambda (s) (first-line (profiler-report:text (started-at s))))
         '(1772953199 1772953200 1793511000 1793514600 1798779599 1798779600))))
