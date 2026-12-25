#!tuna
(import (tuna) (test) (test-runner) (options) (sampler) (metrics) (machine) (machine-test) (sampler-test) (metrics-test latest))

(define (stat-line tree)
  (car (machine-test:split-lines (sampler-test:read-text (string-append tree "/stat")))))

(define (ticks line) (map string->number (cdr (machine-test:words line))))

(define link (sampler-test:scratch "proc"))

(define (processors stat-text)
  (length (filter (lambda (line) (and (> (string-length line) 3) (string=? "cpu" (substring line 0 3))
                                      (char-numeric? (string-ref line 3))))
                  (machine-test:split-lines stat-text))))

(define (pair-of a b) (machine-test:pair-of machine:cpu link a b))

(test "on this machine CPU usage is a share, recorded from the second reading on"
  (sampler-test:wanting machine:cpu 1
    (lambda ()
      (check-equal? #f (metrics:latest machine:cpu-usage '()))
      (test-runner:wait-until (lambda () (metrics:latest machine:cpu-usage '())))
      (let ([usage (metrics-test/latest:latest-value machine:cpu-usage '())])
        (check (flonum? usage))
        (check (<= 0 usage 1)))
      (check-equal? (processors (sampler-test:read-text "/proc/stat")) (length (metrics:label-sets machine:cpu-core-usage))))))

(define model-line
  (find (lambda (line) (and (> (string-length line) 10) (string=? "model name" (substring line 0 10))))
        (machine-test:split-lines (sampler-test:read-text "/proc/cpuinfo"))))

(if model-line
    (test "on this machine the processors' model name labels cpu-model, from the first reading"
      (sampler-test:wanting machine:cpu 3600
        (lambda ()
          (let ([name (car (car (reverse (metrics:label-sets machine:cpu-model))))])
            (check-equal? name
              (substring model-line (- (string-length model-line) (string-length name)) (string-length model-line)))
            (check-equal? 1.0 (metrics-test/latest:latest-value machine:cpu-model (list name)))))))
    (test-runner:skip-test "on this machine the processors' model name labels cpu-model"
      "/proc/cpuinfo names no model"))

(test "on this machine the time since boot is the uptime, in seconds"
  (define (uptime)
    (string->number (car (machine-test:words (car (machine-test:split-lines (sampler-test:read-text "/proc/uptime")))))))
  (let ([before (uptime)])
    (sampler-test:wanting machine:uptime 3600
      (lambda ()
        (check (<= before (metrics-test/latest:latest-value machine:time-since-boot '()) (uptime)))))))

(options:set! machine:proc-root link)

(define (with-model name model)
  (let ([tree (sampler-test:scratch name)])
    (sampler-test:copy-tree! (machine-test:fixture "proc-1") tree)
    (sampler-test:write-text! (string-append tree "/cpuinfo")
      (format "processor\t: 0\nmodel name\t: ~a\n\nprocessor\t: 1\nmodel name\t: ~a\n" model model))
    tree))

(test "the model name is read once for a job, and labels cpu-model at each reading"
  (define (recorded? name)
    (let ([point (metrics:latest machine:cpu-model (list name))])
      (and point (= (car point) (sampler:last-time machine:cpu)))))
  (sampler-test:point! link (with-model "proc-model-a" "Example CPU @ 3.00GHz"))
  (sampler-test:wanting machine:cpu 3600
    (lambda ()
      (check (recorded? "Example CPU @ 3.00GHz"))
      (sampler-test:point! link (with-model "proc-model-b" "Another CPU"))
      (sampler-test:reading! machine:cpu)
      (check (recorded? "Example CPU @ 3.00GHz"))
      (check (not (recorded? "Another CPU"))))))

(test "the time since boot is uptime's first number"
  (let ([tree (sampler-test:scratch "proc-uptime")])
    (sampler-test:copy-tree! (machine-test:fixture "proc-1") tree)
    (sampler-test:write-text! (string-append tree "/uptime") "12345.67 100.00\n")
    (sampler-test:point! link tree)
    (sampler-test:wanting machine:uptime 3600
      (lambda ()
        (check-equal? 12345.67 (metrics-test/latest:latest-value machine:time-since-boot '()))))))

(test "the mode shares of a real pair of readings sum to 1"
  (pair-of (machine-test:fixture "proc-1") (machine-test:fixture "proc-2"))
  (let* ([modes '(user nice system idle iowait irq softirq steal)]
         [shares (map (lambda (m) (metrics:latest machine:cpu-mode-share (list m))) modes)])
    (check (for-all pair? shares))
    (check (apply = (map car shares)))
    (check-compare (lambda (a b) (< (abs (- a b)) 1e-12)) 1.0 (apply + (map cdr shares)))))

(test "a processor gone in the second reading gets no point for it; the others do"
  (let ([gone (sampler-test:variant! "proc-without-cpu15" (machine-test:fixture "proc-2") "stat"
                (lambda (text) (machine-test:replace-line text "cpu15 " #f)))])
    (pair-of (machine-test:fixture "proc-1") gone)
    (let ([time (sampler:last-time machine:cpu)])
      (check-equal? time (car (metrics:latest machine:cpu-core-usage '(0))))
      (check (not (equal? time (car (metrics:latest machine:cpu-core-usage '(15)))))))))

(test "an iowait that goes down counts as no time, so usage is still recorded"
  (let* ([before (ticks (stat-line (machine-test:fixture "proc-1")))]
         [after (list (+ (list-ref before 0) 100) (list-ref before 1) (list-ref before 2) (+ (list-ref before 3) 100)
                      (- (list-ref before 4) 10) (list-ref before 5) (list-ref before 6) (list-ref before 7)
                      (list-ref before 8) (list-ref before 9))]
         [lower (sampler-test:variant! "proc-iowait-lower" (machine-test:fixture "proc-1") "stat"
                  (lambda (text)
                    (machine-test:replace-line text "cpu  "
                      (apply string-append "cpu " (map (lambda (n) (string-append " " (number->string n))) after)))))])
    (pair-of (machine-test:fixture "proc-1") lower)
    (check-equal? (sampler:last-time machine:cpu) (car (metrics:latest machine:cpu-usage '())))
    (check-equal? 0.5 (metrics-test/latest:latest-value machine:cpu-usage '()))))

(options:unset! machine:proc-root)

;; A virtual machine's processors have no frequency files; there the
;; fixture tree stands in for the machine.
(define frequency-root
  (if (file-directory? "/sys/devices/system/cpu/cpu0/cpufreq") "/sys" (machine-test:fixture "sys")))

(define (frequency-processors)
  (list-sort <
    (filter (lambda (cpu) (and cpu (file-directory? (format "~a/devices/system/cpu/cpu~a/cpufreq" frequency-root cpu))))
            (map (lambda (name) (and (> (string-length name) 3) (string=? "cpu" (substring name 0 3))
                                     (string->number (substring name 3 (string-length name)))))
                 (directory-list (string-append frequency-root "/devices/system/cpu"))))))

(test "on this machine each processor's frequency is recorded in hertz, within its limits"
  (options:set! machine:sys-root frequency-root)
  (sampler-test:wanting machine:cpufreq 1
    (lambda ()
      (test-runner:wait-until (lambda () (= (length (frequency-processors)) (length (metrics:label-sets machine:cpu-frequency)))))
      (for-each
        (lambda (cpu)
          (let ([hz (metrics-test/latest:latest-value machine:cpu-frequency (list cpu))]
                [limit (lambda (file)
                         (* 1000 (string->number
                                   (car (machine-test:split-lines
                                          (sampler-test:read-text
                                            (format "~a/devices/system/cpu/cpu~a/cpufreq/~a" frequency-root cpu file)))))))])
            (check (<= (* 0.5 (limit "scaling_min_freq")) hz (* 1.5 (limit "scaling_max_freq"))))))
        (frequency-processors))))
  (options:unset! machine:sys-root))

(test "while nobody wants them, no source of the plugin has an interval, and each metric names its source"
  (for-each (lambda (s) (check-equal? #f (sampler:interval s)))
            (list machine:cpu machine:cpufreq machine:memory machine:load machine:uptime machine:pressure machine:disks
                  machine:file-systems machine:network machine:gpu))
  (check-equal? machine:cpu (metrics:source machine:cpu-usage))
  (check-equal? machine:gpu (metrics:source machine:gpu-busy))
  (check-equal? 'ratio (metrics:unit machine:cpu-usage)))
