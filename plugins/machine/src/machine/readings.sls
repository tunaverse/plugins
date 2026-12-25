(library (machine readings)
  (export cpu-reading cpufreq-reading memory-reading load-reading uptime-reading pressure-reading disks-reading
          file-systems-reading network-reading gpu-reading)
  (import (chezscheme) (procfs) (sysfs) (host) (timeseries) (machine data))

  ;; A rate is taken over the worker's own monotonic interval, so a step of
  ;; the wall clock never enters it.
  (define (with-interval previous now read)
    (and previous (read (- now (car previous)) (cdr previous))))

  (define (find-by name-of name items)
    (find (lambda (x) (equal? (name-of x) name)) items))

  (define (cpu-model fs)
    (let* ([processors (procfs-cpuinfo fs)]
           [entry (and (pair? processors) (assoc "model name" (car processors)))])
      (and entry (cdr entry))))

  ;; The model name is kept from the first reading: cpuinfo grows with
  ;; every processor, and the name stays.
  (define (cpu-reading root kept)
    (let* ([fs (make-procfs root)]
           [model (if kept (car kept) (cpu-model fs))]
           [before (and kept (cdr kept))]
           [after (procfs-cpu-times fs)])
      (values (cons model after)
        (if (and before after)
            (make-cpu-reading
              (cpu-times-usage (car before) (car after))
              (fold-right
                (lambda (a acc)
                  (let ([b (find-by cpu-times-cpu (cpu-times-cpu a) (cdr before))])
                    (if b (cons (cons (cpu-times-cpu a) (cpu-times-usage b a)) acc) acc)))
                '() (cdr after))
              (or (cpu-times-shares (car before) (car after)) '())
              model)
            (make-cpu-reading #f '() '() model)))))

  (define (cpufreq-reading root kept)
    (values #f
      (map (lambda (f) (cons (cpu-frequency-cpu f) (cpu-frequency-current f)))
           (filter cpu-frequency-current (sysfs-cpu-frequencies (make-sysfs root))))))

  (define (memory-reading root kept)
    (let ([m (procfs-meminfo (make-procfs root))])
      (define (value key) (and m (let ([kv (assq key m)]) (and kv (cdr kv)))))
      (values #f
        (make-memory-reading
          (value 'mem-total) (value 'mem-available) (value 'mem-free) (value 'cached) (value 'buffers)
          (and (value 'mem-total) (value 'mem-available) (- (value 'mem-total) (value 'mem-available)))
          (value 'swap-total) (value 'swap-free)))))

  (define (load-reading root kept)
    (let ([l (procfs-loadavg (make-procfs root))])
      (values #f
        (if l
            (make-load-reading (loadavg-one l) (loadavg-five l) (loadavg-fifteen l) (loadavg-running l))
            (make-load-reading #f #f #f #f)))))

  (define (uptime-reading root kept)
    (let ([u (procfs-uptime (make-procfs root))])
      (values #f (and u (uptime-up u)))))

  (define (stall-total p line)
    (and p (line p) (pressure-line-total (line p))))

  (define (pressure-reading root previous)
    (let* ([fs (make-procfs root)]
           [now (timeseries-monotonic)]
           [totals (map (lambda (resource read)
                          (let ([p (read fs)])
                            (make-stall resource (stall-total p pressure-some) (stall-total p pressure-full))))
                        '(cpu memory io)
                        (list procfs-cpu-pressure procfs-memory-pressure procfs-io-pressure))])
      (values (cons now totals)
        (or (with-interval previous now
              (lambda (seconds before)
                (map (lambda (t b)
                       (define (rate total) (and (total t) (total b) (counter-rate (total b) (total t) seconds)))
                       (make-stall (stall-resource t) (rate stall-some) (rate stall-full)))
                     totals before)))
            '()))))

  (define (disks-reading root previous)
    (let* ([now (timeseries-monotonic)]
           [stats (or (procfs-disk-stats (make-procfs root)) '())])
      (values (cons now stats)
        (or (with-interval previous now
              (lambda (seconds before)
                (fold-right
                  (lambda (d acc)
                    (let ([b (find-by disk-stats-name (disk-stats-name d) before)])
                      (define (rate count) (counter-rate (count b) (count d) seconds))
                      (if b
                          (cons (make-disk-rates (disk-stats-name d) (rate disk-stats-bytes-read)
                                                 (rate disk-stats-bytes-written) (rate disk-stats-io-time))
                                acc)
                          acc)))
                  '() stats)))
            '()))))

  (define (prefix? prefix s)
    (and (<= (string-length prefix) (string-length s))
         (string=? prefix (substring s 0 (string-length prefix)))))

  ;; The name diskstats has for the device numbered major and minor, else
  ;; for the device file source: btrfs gives its mounts a number no device
  ;; has, and a mapped device's file is a link to the name diskstats uses.
  (define (disk-of stats major minor source)
    (let ([stat (or (find (lambda (d) (and (eqv? (disk-stats-major d) major) (eqv? (disk-stats-minor d) minor))) stats)
                    (and source (prefix? "/dev/" source)
                         (find-by disk-stats-name (path-last (or (host-real-path source) source)) stats)))])
      (and stat (disk-stats-name stat))))

  (define (mount-disk stats m)
    (disk-of stats (mount-major m) (mount-minor m) (mount-source m)))

  ;; As psutil's disk_partitions: a file system that needs no device is
  ;; left out, zfs excepted, and so is a mount with no source. A mount
  ;; point mounted over is listed once, for the mount that shows.
  (define (file-systems-reading root kept)
    (let* ([fs (make-procfs root)]
           [types (or (procfs-filesystems fs) '())]
           [stats (or (procfs-disk-stats fs) '())]
           [mounts (or (procfs-mounts fs) '())]
           [shown (fold-left
                    (lambda (shown m)
                      (if (exists (lambda (other) (equal? (mount-point other) (mount-point m))) shown)
                          shown
                          (cons m shown)))
                    '()
                    (reverse
                      (filter (lambda (m)
                                (let ([type (assoc (mount-fstype m) types)])
                                  (and (or (equal? (mount-fstype m) "zfs") (and type (not (cdr type))))
                                       (not (member (mount-source m) '("" "none"))))))
                              mounts)))])
      (values #f
        (fold-right
          (lambda (m acc)
            (let ([space (guard (c [(i/o-error? c) #f]) (host-file-system-space (mount-point m)))]
                  ;; A file system with no device, such as a tmpfs, may
                  ;; cover this one, and the space is then its own.
                  [top (find (lambda (other) (equal? (mount-point other) (mount-point m))) (reverse mounts))])
              (if space
                  (cons (make-mount-space (mount-point m) (file-system-space-total space) (file-system-space-free space)
                                          (file-system-space-available space) (mount-disk stats top))
                        acc)
                  acc)))
          '() shown))))

  (define (words line)
    (let loop ([i (- (string-length line) 1)] [end (string-length line)] [acc '()])
      (define (with-word) (if (< (+ i 1) end) (cons (substring line (+ i 1) end) acc) acc))
      (cond
        [(< i 0) (with-word)]
        [(char-whitespace? (string-ref line i)) (loop (- i 1) i (with-word))]
        [else (loop (- i 1) end acc)])))

  (define (file-words file)
    (let ([text (host-read-file file)])
      (if text
          (let ([port (open-input-string text)])
            (let loop ([acc '()])
              (let ([line (get-line port)])
                (if (eof-object? line) (reverse acc) (loop (cons (words line) acc))))))
          '())))

  (define route-up #x1)
  (define route-reject #x200)

  ;; Each default route of a file as (metric . interface). route writes the
  ;; metric in decimal and ipv6_route in hexadecimal, and ipv6_route ends
  ;; with rejecting default routes through lo.
  (define (ipv4-defaults file)
    (fold-right
      (lambda (line acc)
        (if (and (>= (length line) 8)
                 (equal? (list-ref line 1) "00000000")
                 (equal? (list-ref line 7) "00000000")
                 (let ([flags (string->number (list-ref line 3) 16)])
                   (and flags (logtest flags route-up))))
            (cons (cons (string->number (list-ref line 6)) (car line)) acc)
            acc))
      '() (file-words file)))

  (define (ipv6-defaults file)
    (fold-right
      (lambda (line acc)
        (if (and (= (length line) 10)
                 (equal? (list-ref line 1) "00")
                 (for-all (lambda (c) (char=? c #\0)) (string->list (car line)))
                 (let ([flags (string->number (list-ref line 8) 16)])
                   (and flags (logtest flags route-up) (not (logtest flags route-reject)))))
            (cons (cons (string->number (list-ref line 5) 16) (list-ref line 9)) acc)
            acc))
      '() (file-words file)))

  ;; The interface of the IPv4 default route with the lowest metric, or of
  ;; the IPv6 one where there is no IPv4 one; #f with neither.
  (define (default-route-interface root)
    (let* ([routes (let ([v4 (ipv4-defaults (string-append root "/net/route"))])
                     (if (null? v4) (ipv6-defaults (string-append root "/net/ipv6_route")) v4))]
           [sorted (list-sort (lambda (a b) (< (car a) (car b))) routes)])
      (and (pair? sorted) (cdar sorted))))

  (define (network-reading root previous)
    (let* ([now (timeseries-monotonic)]
           [counters (or (procfs-net-dev (make-procfs root)) '())]
           [default-route (default-route-interface root)])
      (values (cons now counters)
        (map (lambda (n)
               (let ([b (and previous (find-by net-counters-interface (net-counters-interface n) (cdr previous)))])
                 (define (rate count) (and b (counter-rate (count b) (count n) (- now (car previous)))))
                 (make-interface-rates (net-counters-interface n) (rate net-counters-rx-bytes) (rate net-counters-tx-bytes)
                                       (net-counters-rx-bytes n) (net-counters-tx-bytes n)
                                       (equal? (net-counters-interface n) default-route))))
             counters))))

  ;; The input is the root and the names of the files the table names, so a
  ;; table entry added later takes effect when the job starts again.
  (define (gpu-reading input kept)
    (let ([fs (make-sysfs (car input))])
      (values #f
        (apply append
          (map (lambda (card)
                 (fold-right
                   (lambda (name acc)
                     (let ([v (drm-card-attribute fs card name)])
                       (if (real? v) (cons (make-card-value (drm-card-name card) name v) acc) acc)))
                   '() (cdr input)))
               (sysfs-drm-cards fs)))))))
