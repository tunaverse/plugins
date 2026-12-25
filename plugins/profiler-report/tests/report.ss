#!tuna
(import (tuna) (test) (test-runner) (buffers) (document) (profiler) (profiler recording) (profiler-report))

(define recording
  (make-recording 1765200000 60000000
    '((sampling-interval . 1) (timed "keys:press!") (unnamed-advice (keys) (web)))
    (list (make-track 0 "main") (make-track 1 "#<job highlight> (syntax-highlighting)"))
    10
    (vector
      (make-timing 10 #f 0 'batch "batch" #f #f (list (make-run 10 1000000 3000000 2000000 1 500000)) '((jobs 13)))
      (make-timing 11 #f 0 'task "web:%handle-item" #f '(web) (list (make-run 10 1000000 1400000 100000 0 0)) '((origin . "web:%handle-item")))
      (make-timing 12 11 0 'call "keys:press!" #f '(web) (list (make-run 10 1100000 1300000 60000 0 0)) '((arguments (record "client") (string 1 "a"))))
      (make-timing 13 12 1 'job "#<job highlight>" #f '(syntax-highlighting) (list (make-run #f 1200000 40000000 0 0 0)) '())
      (make-timing 14 #f 0 'task "batch-ended" #f '(kernel) (list (make-run 10 1500000 3000000 1800000 1 500000)) '((origin . "batch-ended")))
      (make-timing 15 14 0 'plugin "views:draw" "views.sls:120" '(layout) (list (make-run 10 1600000 1900000 300000 0 0)) '((lines . 104)))
      (make-timing 16 #f 0 'idle "idle" #f #f (list (make-run #f 3000000 41000000 46000000 2 4000000)) '((jobs 13)))
      (make-timing 17 #f 0 'batch "batch" #f #f (list (make-run 17 41000000 42000000 300000 0 0)) '())
      (make-timing 18 #f 0 'task "result of #<job highlight>" #f '(syntax-highlighting) (list (make-run 17 41000000 41500000 200000 0 0)) '((origin . "result of #<job highlight>") (cause . 13))))
    (list (make-sample 2000000 1000000 '(web) 12 '(("keys:press!" . #f) ("web:%handle-item" . #f)))
          (make-sample 3000000 1000000 '(web) 12 '(("commands:run" . #f) ("keys:press!" . #f) ("web:%handle-item" . #f))))
    '((allocated . 50000000) (collections . 3) (collection-time . 4500000) (own-allocation . 420000) (dropped-batches . 0) (sampled-collection-time . 500000))
    '("tasks that call no changeable procedure")))

(define (has? text line) (and (string-search text line) #t))

(define (string-search text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (cond
        [(> (+ i m) n) #f]
        [(string=? (substring text i (+ i m)) part) i]
        [else (loop (+ i 1))]))))

(define path (string-append (getenv "HOME") "/key.profile"))

(test "the report reads a recording from a file, in a Tuna that never recorded"
  (check (not (profiler:recording)))
  (call-with-output-file path (lambda (p) (write-recording recording p)))
  (let ([text (profiler-report:text (profiler:read-recording path))])
    (for-each
      (lambda (line) (check (has? text line)))
      '("the profiler's own allocation 0.42 MB, left out of every figure"
        "Totals: 50.00 MB allocated (all threads); 3 collections, 4.50 ms"
        "Sampling was on, so allocation and collection figures include its cost"
        "Not seen: tasks that call no changeable procedure"
        "with no name, counted in the self time of the named piece around it: (keys), (web)"
        "Batch 1  at 0.001 s  2.00 ms  2.00 MB  1 collection 0.50 ms  jobs: #<job highlight>"
        "  task (web) web:%handle-item"
        "    keys:press! a client \"a\""
        "    views:draw views.sls:120  lines 104"
        "Idle 38.00 ms: 46.00 MB by other threads  2 collections 4.00 ms; jobs: #<job highlight>"
        "Batch 2  at 0.041 s"
        "  task (syntax-highlighting) result of #<job highlight>"
        "  #<job highlight> (syntax-highlighting)  started at 0.001 s  ran 38.80 ms"
        "Samples: 2, every 1 ms, 2.50 ms of main-thread CPU time"
        "  collections  0.50 ms"
        "  0.50 ms  20.0%  collections"
        "      1.00 ms  40.0%  commands:run"))
    (check (has? text "self 0.20 ms"))))

(test "the report gives a task's self time apart from the calls inside it"
  (let ([text (profiler-report:text recording)])
    (check (has? text "0.40 ms  self 0.20 ms  0.04 MB"))))

(test "profiler-report shows the report in *Profile*, read-only, and profiler-find-profile shows a file's"
  (check-raises (test-runner:raised-with 'profiler-report "there is no recording") (profiler-report:profiler-report))
  (profiler-report:profiler-find-profile path)
  (let ([b (buffers:find "*Profile*")])
    (check (buffers:read-only? b))
    (check (has? (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b))) "Batch 2"))))

(test "profiler-report-write-profile writes the recording *Profile* shows, and profiler-write-report its report"
  (let ([copy (string-append (getenv "HOME") "/copy.profile")] [report (string-append (getenv "HOME") "/report.txt")])
    (profiler-report:profiler-report-write-profile copy)
    (check-equal? recording (profiler:read-recording copy))
    (profiler-report:profiler-write-report report)
    (check-equal? (profiler-report:text recording) (call-with-input-file report get-string-all))))
