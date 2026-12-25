#!tuna
(import (tuna) (test) (test-runner) (options) (tables) (sampler) (metrics) (machine) (machine-test) (sampler-test) (metrics-test latest))

(define (prefix? prefix s)
  (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(test "memory used is total less available, at the same time"
  (sampler-test:wanting machine:memory 1
    (lambda ()
      (test-runner:wait-until (lambda () (metrics:latest machine:memory-used '())))
      (let ([used (metrics:latest machine:memory-used '())])
        (check-equal? (car used) (car (metrics:latest machine:memory-total '())))
        (check-equal? (cdr used) (- (metrics-test/latest:latest-value machine:memory-total '()) (metrics-test/latest:latest-value machine:memory-available '())))))))

(test "the network filter leaves Docker's veth interfaces out; every other interface of this machine is recorded"
  (options:set! machine:network-filter (lambda (name) (not (prefix? "veth" name))))
  (sampler-test:wanting machine:network 1
    (lambda ()
      (test-runner:wait-until (lambda () (metrics:latest machine:network-receive '("lo"))))
      (let ([interfaces (map car (metrics:label-sets machine:network-receive))])
        (check-equal? (list-sort string<? (remp (lambda (name) (prefix? "veth" name)) (directory-list "/sys/class/net")))
                      (list-sort string<? interfaces)))))
  (options:unset! machine:network-filter))

(test "on this machine the root file system is recorded, and a file system that needs no device is not"
  (sampler-test:wanting machine:file-systems 1
    (lambda ()
      (test-runner:wait-until (lambda () (metrics:latest machine:file-system-size '("/"))))
      (check (>= (metrics-test/latest:latest-value machine:file-system-size '("/")) (metrics-test/latest:latest-value machine:file-system-available '("/")) 1))
      (check (not (member '("/proc") (metrics:label-sets machine:file-system-size)))))))

(define (words-of file)
  (map machine-test:words (machine-test:split-lines (sampler-test:read-text file))))

;; The disk of / is certain where diskstats lists its device's number.
(define root-disk
  (let* ([mount (find (lambda (w) (equal? (list-ref w 4) "/")) (reverse (words-of "/proc/self/mountinfo")))]
         [disk (find (lambda (w) (equal? (string-append (car w) ":" (cadr w)) (list-ref mount 2)))
                     (words-of "/proc/diskstats"))])
    (and disk (caddr disk))))

(if root-disk
    (test "on this machine the root file system's disk is the one diskstats names for its device"
      (sampler-test:wanting machine:file-systems 3600
        (lambda ()
          (check-equal? 1.0 (metrics-test/latest:latest-value machine:file-system-disk (list "/" root-disk))))))
    (test-runner:skip-test "on this machine the root file system has a disk" "no disk has /'s device number"))

(if (exists (lambda (w) (and (> (length w) 7) (equal? (list-ref w 1) "00000000") (equal? (list-ref w 7) "00000000")))
            (words-of "/proc/net/route"))
    (test "on this machine one interface has the default route"
      (sampler-test:wanting machine:network 3600
        (lambda ()
          (check-equal? 1.0
            (apply + (map (lambda (labels) (metrics-test/latest:latest-value machine:network-default-route labels))
                          (metrics:label-sets machine:network-default-route)))))))
    (test-runner:skip-test "on this machine one interface has the default route" "no IPv4 default route"))

(define link (sampler-test:scratch "proc"))

(define (pair-of source a b) (machine-test:pair-of source link a b))

(options:set! machine:proc-root link)

(test "a counter that drops gives no rate for that interval"
  (let ([dropped (sampler-test:variant! "proc-lo-dropped" (machine-test:fixture "proc-2") "net/dev"
                   (lambda (text) (machine-test:replace-line text "    lo: " "    lo: 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0")))])
    (pair-of machine:network (machine-test:fixture "proc-1") dropped)
    (let ([time (sampler:last-time machine:network)])
      (check-equal? time (car (metrics:latest machine:network-receive '("enp2s0"))))
      (check (not (eqv? time (car (metrics:latest machine:network-receive '("lo")))))))))

(test "a kernel without pressure files records no pressure, and the source does not fail"
  (let ([old (sampler-test:variant! "proc-without-pressure" (machine-test:fixture "proc-1") "stat" (lambda (text) text))])
    (for-each (lambda (f) (delete-file (string-append old "/pressure/" f))) '("cpu" "memory" "io"))
    (pair-of machine:pressure old old)
    (check-equal? #f (sampler:failure machine:pressure))
    (check-equal? '() (metrics:label-sets machine:io-pressure-some))))

;; The pair was read seconds apart and is read here within milliseconds, so
;; the rate is only checked for its kind.
(test "pressure is a rate of each file's total, recorded from the second reading on"
  (pair-of machine:pressure (machine-test:fixture "proc-1") (machine-test:fixture "proc-2"))
  (let ([io (metrics-test/latest:latest-value machine:io-pressure-some '())])
    (check (flonum? io))
    (check (>= io 0))
    (check-equal? (sampler:last-time machine:pressure) (car (metrics:latest machine:cpu-pressure-full '())))))

(test "a mount whose file system cannot be asked for its space is skipped and the rest are recorded"
  (let ([ghost (sampler-test:variant! "proc-with-ghost-mount" (machine-test:fixture "proc-1") "self/mountinfo"
                 (lambda (text) (string-append text "999 1 259:9 / /nonexistent-mount rw,relatime - ext4 /dev/ghost rw\n")))])
    (pair-of machine:file-systems ghost ghost)
    (check (metrics:latest machine:file-system-size '("/")))
    (check (not (member '("/nonexistent-mount") (metrics:label-sets machine:file-system-size))))))

;; The label sets recorded at the source's last reading, each with its
;; value: a series of an earlier reading keeps its points.
(define (last-reading source metric)
  (let ([time (sampler:last-time source)])
    (list-sort (lambda (a b) (string<? (car a) (car b)))
      (fold-right
        (lambda (labels acc)
          (let ([point (metrics:latest metric labels)])
            (if (and point (= (car point) time)) (cons (append labels (list (cdr point))) acc) acc)))
        '() (metrics:label-sets metric)))))

(define (tree-with name files)
  (let ([to (sampler-test:scratch name)])
    (sampler-test:copy-tree! (machine-test:fixture "proc-1") to)
    (for-each (lambda (f) (sampler-test:write-text! (string-append to "/" (car f)) (cdr f))) files)
    to))

(define (lines . items) (apply string-append (map (lambda (item) (string-append item "\n")) items)))

(define (net-dev-bytes tree interface)
  (let* ([prefix (string-append interface ":")]
         [line (find (lambda (l) (member prefix (machine-test:words l)))
                     (machine-test:split-lines (sampler-test:read-text (machine-test:fixture (string-append tree "/net/dev")))))]
         [numbers (map string->number (cdr (machine-test:words line)))])
    (values (inexact (list-ref numbers 0)) (inexact (list-ref numbers 8)))))

(test "each interface's total bytes are its counters, an interface new in a reading included"
  (let ([more (tree-with "proc-new-interface"
                (list (cons "net/dev"
                        (string-append (sampler-test:read-text (machine-test:fixture "proc-2/net/dev"))
                          "  tun9: 500 1 0 0 0 0 0 0 700 1 0 0 0 0 0 0\n"))))])
    (pair-of machine:network (machine-test:fixture "proc-1") more)
    (let-values ([(received sent) (net-dev-bytes "proc-2" "lo")])
      (check-equal? received (metrics-test/latest:latest-value machine:network-receive-total '("lo")))
      (check-equal? sent (metrics-test/latest:latest-value machine:network-transmit-total '("lo"))))
    (check-equal? 500.0 (metrics-test/latest:latest-value machine:network-receive-total '("tun9")))
    (check-equal? 700.0 (metrics-test/latest:latest-value machine:network-transmit-total '("tun9")))
    (check-equal? #f (metrics:latest machine:network-receive '("tun9")))))

(define route-header "Iface\tDestination\tGateway \tFlags\tRefCnt\tUse\tMetric\tMask\t\tMTU\tWindow\tIRTT")

(define (through name files)
  (let ([tree (tree-with name files)])
    (pair-of machine:network tree tree))
  (filter (lambda (entry) (= (cadr entry) 1.0)) (last-reading machine:network machine:network-default-route)))

(test "the default route's interface is the IPv4 one of the lowest metric, and every other interface is recorded as 0"
  (check-equal? '(("enp2s0" 1.0))
    (through "proc-routes"
      (list (cons "net/route"
              (lines route-header
                "wlp3s0\t00000000\t0100A8C0\t0003\t0\t0\t600\t00000000\t0\t0\t0"
                "enp2s0\t00000000\t0100A8C0\t0003\t0\t0\t100\t00000000\t0\t0\t0"
                "enp2s0\t0000A8C0\t00000000\t0001\t0\t0\t50\t00FFFFFF\t0\t0\t0")))))
  (check (member '("wlp3s0" 0.0) (last-reading machine:network machine:network-default-route)))
  (check (member '("lo" 0.0) (last-reading machine:network machine:network-default-route))))

(define (ipv6-default metric flags interface)
  (string-append "00000000000000000000000000000000 00 00000000000000000000000000000000 00 "
    "fe8000000000000008580add6f23b6d8 " metric " 00000001 00000000 " flags " " interface))

(test "with no IPv4 default route the IPv6 one is taken, a rejecting route left out; with neither, no interface"
  (check-equal? '(("wlp3s0" 1.0))
    (through "proc-routes-v6"
      (list (cons "net/route" (lines route-header))
            (cons "net/ipv6_route"
              (lines (ipv6-default "ffffffff" "00200200" "lo") (ipv6-default "00000258" "00000003" "wlp3s0"))))))
  (check-equal? '() (through "proc-no-routes" '())))

(test "a mount's disk is the diskstats name of its device, by number and else by its source"
  (let ([tree (tree-with "proc-devices"
                (list
                  (cons "self/mountinfo"
                    (lines "30 1 259:4 / / rw - ext4 /dev/nvme1n1p2 rw"
                           "31 30 253:0 / /usr rw - ext4 /dev/mapper/vg-root rw"
                           "32 30 0:33 / /etc rw - btrfs /dev/nvme0n1p1 rw"
                           "33 30 0:41 / /tmp rw - zfs tank/data rw"
                           "34 31 259:1 / /usr/share rw - ext4 /dev/nvme0n1p1 rw"
                           "35 34 0:50 / /usr/share rw - tmpfs tmpfs rw"))
                  (cons "diskstats"
                    (string-append (sampler-test:read-text (machine-test:fixture "proc-1/diskstats"))
                      " 253       0 dm-0 1 0 8 0 1 0 8 0 0 0 0 0 0 0 0 0 0\n"))))])
    (pair-of machine:file-systems tree tree)
    (check-equal? '(("/" "nvme1n1p2" 1.0) ("/etc" "nvme0n1p1" 1.0) ("/usr" "dm-0" 1.0))
      (last-reading machine:file-systems machine:file-system-disk))
    (check (metrics:latest machine:file-system-size '("/tmp")))
    (check (metrics:latest machine:file-system-size '("/usr/share")))))

(test "setting the root restarts the sources; readings then come from the new root"
  (let ([fixture-free (* 1024 (string->number (cadr (machine-test:words (find (lambda (l) (prefix? "MemFree:" l))
                                                                    (machine-test:split-lines
                                                                      (sampler-test:read-text (machine-test:fixture "proc-1/meminfo"))))))))])
    (sampler-test:wanting machine:memory 3600
      (lambda ()
        (options:set! machine:proc-root (machine-test:fixture "proc-1"))
        (test-runner:wait-until (lambda () (eqv? (exact (metrics-test/latest:latest-value machine:memory-free '())) fixture-free)))
        (options:set! machine:proc-root "/proc")
        (test-runner:wait-until (lambda () (not (eqv? (exact (metrics-test/latest:latest-value machine:memory-free '())) fixture-free))))))))

(options:set! machine:sys-root
  (sampler-test:linked-tree! "sys" (machine-test:fixture "sys")
    '(("devices/pci0000:00/0000:00:08.1/0000:c5:00.0/drm/card0/device" . "../../../0000:c5:00.0"))))

(metrics:define-metric gtt-used (unit bytes) (labels card))

(test "a table entry for another file of the card fills the metric it names, from the next restart"
  (tables:set! machine:gpu-attributes "mem_info_gtt_used" (cons gtt-used 1))
  (sampler-test:wanting machine:gpu 3600
    (lambda ()
      (test-runner:wait-until (lambda () (metrics:latest gtt-used '("card0"))))
      (check-equal? (exact (metrics-test/latest:latest-value gtt-used '("card0")))
        (string->number (car (machine-test:split-lines
                               (sampler-test:read-text
                                 (machine-test:fixture "sys/devices/pci0000:00/0000:00:08.1/0000:c5:00.0/mem_info_gtt_used"))))))
      (check-equal? 0.0 (metrics-test/latest:latest-value machine:gpu-busy '("card0")))))
  (tables:remove! machine:gpu-attributes "mem_info_gtt_used"))
