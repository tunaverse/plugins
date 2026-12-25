#!tuna
(import (tuna) (test) (test-runner) (metrics) (machine) (sensors) (sampler) (system-processes) (top readings) (top rows))

;; Readings of the test's own, two seconds apart, up to a time now.
(define now (let ([t (current-time)]) (+ (time-second t) 0.0)))

(define (at steps-back) (- now (* 2 steps-back)))

(define (record-all! m labels . values)
  (let loop ([values values] [n (- (length values) 1)])
    (unless (null? values)
      (when (car values) (metrics:record! m labels (car values) (at n)))
      (loop (cdr values) (- n 1)))))

(define (moment . sources) (map (lambda (s) (cons s now)) sources))

;; Without the slots a short history has before it.
(define (slots history)
  (let drop ([l (vector->list (top/readings:history-slots history))]) (if (and (pair? l) (not (car l))) (drop (cdr l)) (list->vector l))))

(test "nothing is wanted until asked for, each source once, and what is no longer shown is let go"
  (check-equal? #f (sampler:interval machine:memory))
  (top/readings:want! '(memory processes cpu) 3600 void)
  (check-equal? '(3600 3600) (map sampler:interval (list machine:memory machine:cpu)))
  (check (top/readings:wanted? machine:memory))
  (top/readings:want! '(cpu) 3600 void)
  (check-equal? '(#f 3600) (map sampler:interval (list machine:memory machine:cpu)))
  (top/readings:want! '() 1 void)
  (check-equal? #f (sampler:interval machine:cpu)))

(test "processes and sensors are read no more often than they can be, and a screen does not wait for them"
  (top/readings:want! '(processes cpu) 1/10 void)
  (check-equal? '(1/10 1/2 1) (map sampler:interval (list machine:cpu system-processes:source sensors:hwmon)))
  (top/readings:want! '(processes cpu) 5 void)
  (check-equal? '(5 5 5) (map sampler:interval (list machine:cpu system-processes:source sensors:hwmon)))
  (top/readings:want! '() 1 void))

(test "a reading a little late moves none before it, and says how far it is past the graph's end"
  (define (at-time t) (list (cons machine:memory t)))
  (check-equal? 0.0 (top/readings:past-grid (at-time now) 7))
  (check-equal? 0.25 (top/readings:past-grid (at-time (+ now 1.75)) 7))
  (check-equal? -0.25 (top/readings:past-grid (at-time (+ now 5.25)) 7)))

(define (network-of chosen) (top/readings:take-network (moment machine:network) 2 chosen))

(for-each
  (lambda (name total route received)
    (record-all! machine:network-receive-total (list name) total)
    (record-all! machine:network-transmit-total (list name) 0)
    (record-all! machine:network-default-route (list name) route)
    (apply record-all! machine:network-receive (list name) received)
    (record-all! machine:network-transmit (list name) 1.0))
  '("lo" "veth0" "wlan0" "eth0") '(900 0 50 70) '(0 0 0 1) '((1.0) (0.0) (5.0 6.0) (300.0 20.0 40.0)))

(test "the interface shown first has the default route; those that never carried a byte are left out and loopback is last"
  (let ([n (network-of #f)])
    (check-equal? "eth0" (top/readings:network-interface n))
    (check-equal? '("wlan0" "eth0" "lo") (top/readings:network-interfaces n))
    (check-equal? 40.0 (top/readings:direction-rate (top/readings:network-received n)))
    (check-equal? '#(300.0 20.0 40.0) (slots (top/readings:direction-history (top/readings:network-received n))))))

(test "the interface chosen shows, and the default again once it is gone"
  (check-equal? "wlan0" (top/readings:network-interface (network-of "wlan0")))
  (check-equal? '("veth0" ("veth0" "wlan0" "eth0" "lo"))
    (let ([n (network-of "veth0")]) (list (top/readings:network-interface n) (top/readings:network-interfaces n))))
  (check-equal? "eth0" (top/readings:network-interface (network-of "usb0"))))

(define (peak-of name) (top/readings:direction-peak (top/readings:network-received (network-of name))))

(test "a peak is the highest rate of a reading since readings began"
  (sampler:sampled machine:network now)
  (check-equal? 40.0 (peak-of "eth0"))
  (metrics:record! machine:network-receive '("eth0") 7.0 (+ now 0.5))
  (sampler:sampled machine:network (+ now 0.5))
  (check-equal? 40.0 (peak-of "eth0")))

(record-all! machine:memory-total '() 100.0)
(record-all! machine:memory-available '() 90.0 80.0 70.0)

(test "a history has a slot a reading, the figure is the last reading's, and one not read is unknown"
  (let ([m (top/readings:take-memory (moment machine:memory) 2)])
    (check-equal? '#(90.0 80.0 70.0) (slots (top/readings:memory-available-history m)))
    (check-equal? 42 (top/readings:history-seconds (top/readings:memory-available-history m)))
    (check-equal? '(70.0 #f) (list (top/readings:memory-available m) (top/readings:memory-free m)))))

(record-all! machine:cpu-usage '() 0.5)
(record-all! sensors:cpu-temperature '("k10temp" "a" "Tctl") 40.0 60.0)
(record-all! machine:gpu-busy '("card0") 0.25)
(record-all! machine:gpu-memory-used '("card0") 10.0)
(record-all! machine:gpu-memory-total '("card0") 40.0)
(record-all! sensors:temperature '("amdgpu" "b" "edge") 50.0)
(record-all! sensors:temperature-crit '("amdgpu" "b" "edge") 110.0)
(record-all! sensors:power '("amdgpu" "b" "PPT") 20.0 10.0)

(define (gauge g) (list (top/readings:gauge-value g) (top/readings:gauge-top g)))

(test "a temperature runs to its sensor's limit, or to a usual one when its driver gives none"
  (check-equal? '(60.0 95) (gauge (top/readings:cpu-temperature (top/readings:take-cpu (moment machine:cpu sensors:hwmon) 2)))))

(test "a machine's one card has its sensors' readings and its maker's name, and power is drawn against the most it has been"
  (let ([g (car (top/readings:take-gpus (moment machine:gpu sensors:hwmon) 2))])
    (check-equal? '("AMD" (10.0 40.0) (50.0 110.0) (10.0 22.0))
      (list (top/readings:gpu-maker g) (gauge (top/readings:gpu-memory g)) (gauge (top/readings:gpu-temperature g))
            (map (lambda (v) (/ (round (* 10 v)) 10)) (gauge (top/readings:gpu-power g)))))))

(record-all! machine:gpu-busy '("card1") 0.5)

(test "with two cards nothing says which a sensor is on, so neither has one"
  (check-equal? '((#f #f) (#f #f))
    (map (lambda (g) (list (top/readings:gpu-maker g) (top/readings:gpu-temperature g))) (top/readings:take-gpus (moment machine:gpu sensors:hwmon) 2))))

(test "before a source's first reading there is nothing"
  (check-equal? #f (top/readings:take-memory '() 2))
  (check-equal? '() (top/readings:take-disks '() 2)))

(record-all! machine:file-system-size '("/") 1000.0)
(record-all! machine:file-system-free '("/") 400.0)
(record-all! machine:file-system-available '("/") 300.0)
(record-all! machine:file-system-size '("/mnt") 10.0)
(record-all! machine:file-system-disk '("/" "sda1") 1)
(record-all! machine:disk-read '("sda1") 5.0)
(record-all! machine:disk-busy '("sda1") 0.5)

(test "a file system has its disk's traffic, and none when its disk is not known"
  (let ([disks (top/readings:take-disks (moment machine:file-systems machine:disks) 2)])
    (check-equal? '("/" "/mnt") (map top/readings:disk-mount disks))
    (check-equal? '(5.0 #f) (map top/readings:disk-read disks))
    (check-equal? #f (top/readings:disk-busy-history (cadr disks)))))

(record-all! machine:file-system-size '("/data") 20.0)
(record-all! machine:file-system-size '("/a/data") 20.0)
(record-all! machine:file-system-disk '("/data" "sdb1") 1)
(record-all! machine:file-system-disk '("/a/data" "sdb1") 1)

(test "a file system mounted a second time shows once, at its shortest path"
  (check-equal? '("/" "/data" "/mnt")
    (list-sort string<? (map top/readings:disk-mount (top/readings:take-disks (moment machine:file-systems machine:disks) 2)))))

(define (wait-for-readings n)
  (unless (= n 0)
    (let ([before (sampler:last-time system-processes:source)])
      (test-runner:wait-until (lambda () (not (eqv? before (sampler:last-time system-processes:source)))))
      (wait-for-readings (- n 1)))))

(test "a process's memory has a gap for the time the list was hidden, though another had it read"
  (top/readings:want! '(processes) 1/5 void)
  (wait-for-readings 2)
  (sampler:want system-processes:source 1/5)
  (top/readings:want! '() 1 void)
  (wait-for-readings 6)
  (top/readings:want! '(processes) 1/5 void)
  (wait-for-readings 2)
  (let* ([taken (top/readings:take-processes 0)]
         [own (find (lambda (p) (= (get-process-id) (process-pid p))) (top/readings:processes-list taken))]
         [sizes (vector->list (slots (top/readings:memory-history taken own (top/readings:moment) 1/5)))])
    (check (car sizes))
    (check (memq #f sizes))
    (check (car (last-pair sizes))))
  (top/readings:want! '() 1 void)
  (sampler:unwant system-processes:source))
