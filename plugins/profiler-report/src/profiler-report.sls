#!tuna
(plugin profiler-report)
(import (profiler) (profiler recording) (buffers) (document) (layout) (modes) (commands) (ask) (options) (tables) (hooks)
        (only (datetime) format-date-time instant->zoned-date-time make-instant local-time-zone))

(tables:define-table keymap "Keys in *Profile*.")

(hooks:define-hook mode-hook "Called in each buffer that turns on profiler-report:mode.")

(modes:define-major-mode mode (parent modes:special) (lighter "Profile") (keymap keymap) (hook mode-hook) (plugin-only #t))

;;; Figures

(define (%ms ns) (format "~,2f ms" (/ ns 1e6)))

(define (%mb bytes) (format "~,2f MB" (/ bytes 1e6)))

(define (%seconds ns) (format "~,3f s" (/ ns 1e9)))

(define (%pad s n) (if (>= (string-length s) n) s (string-append s (make-string (- n (string-length s)) #\space))))

(define (%joined strings separator)
  (if (null? strings)
      ""
      (fold-left (lambda (all s) (string-append all separator s)) (car strings) (cdr strings))))

(define (%date seconds)
  (format-date-time "%Y-%m-%d %H:%M:%S" (instant->zoned-date-time (make-instant seconds 0) (local-time-zone))))

(define (%collections n time)
  (if (= n 0) "" (format "  ~a collection~a ~a" n (if (= n 1) "" "s") (%ms time))))

(define (%sum f items) (fold-left (lambda (s x) (+ s (f x))) 0 items))

(define (%argument a)
  (cond
    [(and (pair? a) (eq? (car a) 'string))
     (let ([n (cadr a)] [text (caddr a)])
       (if (> n (string-length text)) (format "~s… (~a characters)" text n) (format "~s" text)))]
    [(and (pair? a) (eq? (car a) 'procedure)) (if (cadr a) (format "~a" (cadr a)) "a procedure")]
    [(and (pair? a) (eq? (car a) 'record)) (format "a ~a" (cadr a))]
    [(and (pair? a) (memq (car a) '(list vector bytevector))) (format "a ~a of ~a" (car a) (cadr a))]
    [(and (pair? a) (memq (car a) '(pair other))) (format "a ~a" (car a))]
    [else (format "~s" a)]))

(define %shown-elsewhere '(origin cause disturbed returned jobs arguments))

(define (%facts-text t)
  (let ([arguments (timing-fact t 'arguments '())]
        [notes (remp (lambda (f) (memq (car f) %shown-elsewhere)) (timing-facts t))])
    (string-append
      (if (null? arguments) "" (string-append " " (%joined (map %argument arguments) " ")))
      (if (null? notes) "" (string-append "  " (%joined (map (lambda (f) (format "~a ~s" (car f) (cdr f))) notes) ", ")))
      (if (timing-fact t 'returned #t) "" "  (left without returning)"))))

;;; What a recording holds, worked out once per report

(define (%runs-allocated runs) (%sum run-allocated runs))

(define (%inside? inner outer)
  (and (run-end inner) (run-end outer)
       (>= (run-start inner) (run-start outer)) (<= (run-end inner) (run-end outer))))

(define (%children r t)
  (filter values (map (lambda (id) (recording-timing r id)) (hashtable-ref (recording-children r) (timing-id t) '()))))

(define (%self-allocated r t runs)
  (let ([child-runs (apply append (map timing-runs (%children r t)))])
    (%sum (lambda (run)
            (- (run-allocated run)
               (%sum run-allocated (filter (lambda (c) (%inside? c run)) child-runs))))
          runs)))

(define (%of-kind r kind)
  (filter (lambda (t) (eq? (timing-kind t) kind)) (vector->list (recording-timings r))))

(define (%job-names r ids)
  (%joined (map (lambda (id) (let ([j (recording-timing r id)]) (if j (timing-name j) (format "job ~a" id)))) ids) ", "))

(define (%first-start t runs) (if (null? runs) 0 (run-start (car runs))))

;;; The report

(define (%header r p)
  (let ([totals (recording-totals r)] [settings (recording-settings r)])
    (define (total key) (cdr (assq key totals)))
    (fprintf p "Profile ~a, ~a; ~a batches; ~a jobs; ~a samples; the profiler's own allocation ~a, left out of every figure\n"
      (%date (recording-started r)) (%seconds (recording-duration r))
      (length (%of-kind r 'batch)) (length (%of-kind r 'job)) (length (recording-samples r))
      (%mb (total 'own-allocation)))
    (fprintf p "Totals: ~a allocated (all threads); ~a collections, ~a\n"
      (%mb (total 'allocated)) (total 'collections) (%ms (total 'collection-time)))
    (unless (= 0 (total 'dropped-batches))
      (fprintf p "~a older batches were dropped (profiler:kept-batches)\n" (total 'dropped-batches)))
    (when (and (pair? (recording-samples r)) (pair? (%of-kind r 'batch)))
      (fprintf p "Sampling was on, so allocation and collection figures include its cost\n"))
    (fprintf p "Not seen: ~a\n" (%joined (recording-unseen r) "; "))
    (let ([unnamed (cond [(assq 'unnamed-advice settings) => cdr] [else '()])])
      (unless (null? unnamed)
        (fprintf p "Advice on batch-ended with no name, counted in the self time of the named piece around it: ~a\n"
          (%joined (map (lambda (o) (format "~a" o)) unnamed) ", "))))
    (newline p)))

(define (%timing-label t)
  (case (timing-kind t)
    [(task) (format "task ~a ~a" (timing-owner t) (timing-name t))]
    [(plugin) (format "~a ~a" (timing-name t) (or (timing-source t) ""))]
    [(job) (format "job ~a ~a" (timing-name t) (timing-owner t))]
    [else (timing-name t)]))

(define (%tree-line r t runs depth p)
  (let ([total (%sum run-duration runs)]
        [self (%sum (lambda (run) (- (run-duration run)
                                     (%sum run-duration (filter (lambda (c) (%inside? c run))
                                                          (apply append (map timing-runs (%children r t)))))))
                    runs)])
    (fprintf p "~a~a  ~a  self ~a  ~a~a~a\n"
      (make-string (* 2 depth) #\space)
      (%pad (string-append (%timing-label t) (%facts-text t)) (max 0 (- 64 (* 2 depth))))
      (%ms total) (%ms self) (%mb (%self-allocated r t runs))
      (%collections (%sum run-collections runs) (%sum run-collection-time runs))
      (if (> (length runs) 1) (format "  ~a runs" (length runs)) ""))))

(define (%tree r t batch depth p)
  (let ([runs (timing-runs-in t batch)])
    (unless (null? runs)
      (%tree-line r t runs depth p)
      (for-each (lambda (c) (%tree r c batch (+ depth 1) p))
        (list-sort (lambda (a b) (< (%first-start a (timing-runs-in a batch)) (%first-start b (timing-runs-in b batch))))
                   (filter (lambda (c) (pair? (timing-runs-in c batch))) (%children r t)))))))

(define (%batch-members r)
  (let ([members (make-eqv-hashtable)])
    (vector-for-each
      (lambda (t)
        (for-each
          (lambda (run)
            (when (run-batch run)
              (hashtable-update! members (run-batch run)
                (lambda (ts) (if (and (pair? ts) (eq? (car ts) t)) ts (cons t ts)))
                '())))
          (timing-runs t)))
      (recording-timings r))
    members))

(define (%timeline r p)
  (let ([members (%batch-members r)] [number 0])
    (for-each
      (lambda (t)
        (case (timing-kind t)
          [(batch)
           (set! number (+ number 1))
           (let ([run (car (timing-runs t))] [id (timing-id t)])
             (fprintf p "Batch ~a  at ~a  ~a  ~a~a~a\n"
               number (%seconds (run-start run)) (%ms (run-duration run)) (%mb (run-allocated run))
               (%collections (run-collections run) (run-collection-time run))
               (let ([jobs (timing-fact t 'jobs '())]) (if (null? jobs) "" (string-append "  jobs: " (%job-names r jobs)))))
             (for-each (lambda (task) (%tree r task id 1 p))
               (list-sort (lambda (a b) (< (%first-start a (timing-runs-in a id)) (%first-start b (timing-runs-in b id))))
                          (filter (lambda (m) (eq? (timing-kind m) 'task)) (hashtable-ref members id '())))))]
          [(idle)
           (let ([run (car (timing-runs t))])
             (fprintf p "Idle ~a: ~a by other threads~a~a\n"
               (%ms (run-duration run)) (%mb (run-allocated run))
               (%collections (run-collections run) (run-collection-time run))
               (let ([jobs (timing-fact t 'jobs '())]) (if (null? jobs) "" (string-append "; jobs: " (%job-names r jobs))))))]
          [else (void)]))
      (vector->list (recording-timings r)))
    (newline p)))

(define (%jobs r p)
  (let ([jobs (%of-kind r 'job)])
    (unless (null? jobs)
      (fprintf p "Jobs\n")
      (for-each
        (lambda (j)
          (let ([run (car (timing-runs j))])
            (fprintf p "  ~a ~a  started at ~a  ~a\n" (timing-name j) (timing-owner j) (%seconds (run-start run))
              (if (run-end run) (string-append "ran " (%ms (run-duration run))) "still running"))))
        jobs)
      (newline p))))

(define (%table p title header rows)
  (unless (null? rows)
    (fprintf p "~a\n" title)
    (fprintf p "  ~a~a\n" (%pad (car header) 56) (%joined (map (lambda (h) (%pad h 12)) (cdr header)) ""))
    (for-each
      (lambda (row) (fprintf p "  ~a~a\n" (%pad (car row) 56) (%joined (map (lambda (c) (%pad c 12)) (cdr row)) "")))
      rows)
    (newline p)))

(define (%group key items)
  (let ([table (make-hashtable equal-hash equal?)] [order '()])
    (for-each
      (lambda (x)
        (let ([k (key x)])
          (unless (hashtable-contains? table k) (set! order (cons k order)))
          (hashtable-update! table k (lambda (xs) (cons x xs)) '())))
      items)
    (map (lambda (k) (cons k (reverse (hashtable-ref table k '())))) (reverse order))))

(define (%by-owner r p)
  (let ([rows (map (lambda (g)
                     (let ([ts (cdr g)])
                       (list (%sum timing-duration ts)
                             (format "~a" (car g)) (format "~a" (length ts)) (%ms (%sum timing-duration ts))
                             (%mb (%sum (lambda (t) (%runs-allocated (timing-runs t))) ts))
                             (format "~a" (%sum (lambda (t) (%sum run-collections (timing-runs t))) ts)))))
                   (%group timing-owner (%of-kind r 'task)))])
    (%table p "By task owner, over every run of its tasks"
      '("Owner" "Tasks" "Time" "Allocated" "Collections")
      (map cdr (list-sort (lambda (a b) (> (car a) (car b))) rows)))))

(define (%module-of name)
  (let loop ([i (- (string-length name) 1)])
    (cond
      [(< i 0) name]
      [(char=? (string-ref name i) #\:) (substring name 0 i)]
      [else (loop (- i 1))])))

(define (%by-plugin r p)
  (let ([rows (map (lambda (g)
                     (let* ([ts (cdr g)] [self (%sum (lambda (t) (timing-self-time r t #f)) ts)])
                       (list self (car g) (format "~a" (length ts)) (%ms self)
                             (%mb (%sum (lambda (t) (%self-allocated r t (timing-runs t))) ts)))))
                   (%group (lambda (t) (%module-of (timing-name t))) (%of-kind r 'call)))])
    (%table p "By plugin, the self time and self allocation of its timed procedures"
      '("Plugin" "Calls" "Self time" "Allocated")
      (map cdr (list-sort (lambda (a b) (> (car a) (car b))) rows)))))

(define (%quantile sorted q)
  (list-ref sorted (min (- (length sorted) 1) (exact (floor (* q (length sorted)))))))

(define (%by-name r p)
  (let ([rows (map (lambda (g)
                     (let* ([ts (cdr g)] [durations (list-sort < (map timing-duration ts))]
                            [total (%sum values durations)])
                       (list total
                             (format "~a ~a" (car (car g)) (cdr (car g)))
                             (format "~a" (length ts)) (%ms total)
                             (%ms (%sum (lambda (t) (timing-self-time r t #f)) ts))
                             (%ms (%quantile durations 0.5)) (%ms (%quantile durations 0.95)) (%ms (car (last-pair durations)))
                             (%mb (%sum (lambda (t) (%runs-allocated (timing-runs t))) ts))
                             (format "~a" (%sum (lambda (t) (%sum run-collections (timing-runs t))) ts)))))
                   (%group (lambda (t) (cons (timing-kind t) (timing-name t)))
                     (filter (lambda (t) (memq (timing-kind t) '(call plugin task job))) (vector->list (recording-timings r)))))])
    (%table p "By procedure and timing name"
      '("Kind and name" "Count" "Total" "Self" "Median" "p95" "Max" "Allocated" "Collections")
      (map cdr (list-sort (lambda (a b) (> (car a) (car b))) rows)))))

(define-record-type (%node %make-node %node?) (fields name (mutable weight) (mutable children)))

(define (%frame-name frame) (format "~a" (or (car frame) "?")))

(define (%add-stack! node frames weight)
  (%node-weight-set! node (+ (%node-weight node) weight))
  (unless (null? frames)
    (let* ([name (%frame-name (car frames))]
           [child (or (find (lambda (c) (equal? (%node-name c) name)) (%node-children node))
                      (let ([c (%make-node name 0 '())])
                        (%node-children-set! node (cons c (%node-children node)))
                        c))])
      (%add-stack! child (cdr frames) weight))))

(define (%print-node node total depth p)
  (fprintf p "~a~a  ~,1f%  ~a\n" (make-string (* 2 depth) #\space) (%ms (%node-weight node))
    (* 100. (/ (%node-weight node) (max 1 total))) (%node-name node))
  (for-each (lambda (c) (%print-node c total (+ depth 1) p))
    (list-sort (lambda (a b) (> (%node-weight a) (%node-weight b))) (%node-children node))))

(define (%samples r p)
  (let ([samples (recording-samples r)])
    (unless (null? samples)
      (let* ([collecting (cdr (assq 'sampled-collection-time (recording-totals r)))]
             [total (+ collecting (%sum sample-weight samples))])
        (fprintf p "Samples: ~a, every ~a ms, ~a of main-thread CPU time\n" (length samples)
          (cdr (assq 'sampling-interval (recording-settings r))) (%ms total))
        (for-each
          (lambda (g)
            (fprintf p "  ~a  ~a samples  ~a\n" (car g) (length (cdr g)) (%ms (%sum sample-weight (cdr g)))))
          (list-sort (lambda (a b) (> (length (cdr a)) (length (cdr b)))) (%group sample-owner samples)))
        (fprintf p "  collections  ~a\n" (%ms collecting))
        (fprintf p "Call tree, outermost first (at most 16 frames, below the kernel's timer handler)\n")
        (let ([root (%make-node "all" 0 '())])
          (for-each (lambda (s) (%add-stack! root (reverse (sample-frames s)) (sample-weight s))) samples)
          (%add-stack! root (list (cons "collections" #f)) collecting)
          (for-each (lambda (c) (%print-node c total 1 p))
            (list-sort (lambda (a b) (> (%node-weight a) (%node-weight b))) (%node-children root))))
        (newline p)))))

(define (text recording)
  "Returns the report of recording: each batch with its tasks and timings, the idle intervals, the jobs, totals by task owner, by plugin and by procedure and timing name, the samples' call tree, and what the recorder could not see."
  (unless (recording? recording) (assertion-violation 'profiler-report:text "not a recording" recording))
  (call-with-string-output-port
    (lambda (p)
      (%header recording p)
      (%timeline recording p)
      (%jobs recording p)
      (%by-owner recording p)
      (%by-plugin recording p)
      (%by-name recording p)
      (%samples recording p))))

(define (%last-recording who)
  (or (profiler:recording) (assertion-violation who "there is no recording")))

(define (%write-file! path write-to)
  (call-with-port (open-file-output-port path (file-options no-fail) (buffer-mode block) (native-transcoder))
    write-to))

(define (write! path)
  "Writes the report of profiler:recording to the file at path, replacing it. Raises when there is no recording."
  (unless (string? path) (assertion-violation 'profiler-report:write! "not a string" path))
  (let ([report (text (%last-recording 'profiler-report:write!))])
    (%write-file! path (lambda (port) (put-string port report)))))

;;; *Profile*

(define %shown #f)

(define (%shown-recording who)
  (or %shown (%last-recording who)))

;; The text sits inside the buffer's one node, between its two ends.
(define (%show! recording)
  (let ([b (or (buffers:find "*Profile*")
               (let ([b (buffers:make "*Profile*" "")])
                 (buffers:set-silent! b #t)
                 (modes:set-major-mode mode b)
                 (buffers:set-read-only! b #t)
                 b))])
    (buffers:with-read-only-inhibited b
      (buffers:replace! b 1 (- (document:length (buffers:document b)) 1) (text recording)))
    (layout:display-buffer b)))

(commands:define-command (profiler-report)
  "Shows *Profile*, the report of the last recording, or of the one being made so far."
  (set! %shown #f)
  (%show! (%last-recording 'profiler-report)))

(commands:define-command (profiler-find-profile [path (ask:file-name "Find profile: ")])
  "Reads the recording in the file at PATH and shows its report in *Profile*."
  (let ([r (profiler:read-recording path)])
    (set! %shown r)
    (%show! r)))

(commands:define-command (profiler-write-report [path (ask:new-file-name "Write report to file: ")])
  "Writes the report *Profile* shows, else that of the last recording, to the file at PATH."
  (let ([report (text (%shown-recording 'profiler-write-report))])
    (%write-file! path (lambda (port) (put-string port report)))))

(commands:define-command (profiler-report-write-profile [path (ask:new-file-name "Write profile to file: ")])
  "Writes the recording *Profile* shows, else the last recording, to the file at PATH as Scheme data, which profiler-find-profile reads."
  (let ([r (%shown-recording 'profiler-report-write-profile)])
    (%write-file! path (lambda (port) (write-recording r port)))))

(commands:define-command (%refresh)
  "Shows again in *Profile* the report it shows, of the last recording when it showed that."
  (%show! (%shown-recording 'profiler-report)))

(define (%set-revert!) (options:set-local! buffers:revert-function %refresh))

(hooks:add! mode-hook %set-revert!)

(for-each (lambda (command) (tables:set! commands:command-modes command #t))
  (list profiler-find-profile profiler-report profiler-report-write-profile profiler-write-report))
