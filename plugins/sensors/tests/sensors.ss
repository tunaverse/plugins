#!tuna
(import (tuna) (test) (test-runner) (options) (sampler) (metrics) (sensors) (sampler-test) (metrics-test latest))

(define (fixture name)
  (string-append (test-runner:plugins-folder) "/sensors/tests/lib/sensors-test/fixtures/" name))

(define sys
  (sampler-test:linked-tree! "sys" (fixture "sys")
    '(("devices/virtual/thermal/thermal_zone0/hwmon0/device" . "../../thermal_zone0")
      ("devices/virtual/thermal/thermal_zone1/hwmon4/device" . "../../thermal_zone1")
      ("devices/pci0000:00/0000:00:18.3/hwmon/hwmon3/device" . "../../../0000:00:18.3")
      ("devices/pci0000:00/0000:00:02.4/0000:04:00.0/nvme/nvme1/hwmon2/device" . "../../nvme1")
      ("devices/pci0000:00/0000:00:01.2/0000:01:00.0/nvme/nvme0/hwmon1/device" . "../../nvme0")
      ("devices/pci0000:00/0000:00:08.1/0000:c5:00.0/hwmon/hwmon5/device" . "../../../0000:c5:00.0"))))

;; A virtual machine has no temperature sensors; there the fixture tree
;; stands in for the machine.
(define temperature-root
  (if (exists (lambda (chip)
                (exists (lambda (name) (and (> (string-length name) 4) (string=? "temp" (substring name 0 4))))
                        (directory-list (string-append "/sys/class/hwmon/" chip))))
              (if (file-directory? "/sys/class/hwmon") (directory-list "/sys/class/hwmon") '()))
      "/sys"
      sys))

(define (chip-names root)
  (map (lambda (chip)
         (let ([text (call-with-input-file (format "~a/class/hwmon/~a/name" root chip) get-string-all)])
           (substring text 0 (- (string-length text) 1))))
       (directory-list (string-append root "/class/hwmon"))))

(test "on this machine its temperatures are recorded in degrees, labelled by chip, device and sensor"
  (options:set! sensors:sys-root temperature-root)
  (sampler-test:wanting sensors:hwmon 5
    (lambda ()
      (let ([labels (metrics:label-sets sensors:temperature)])
        (check (pair? labels))
        (for-each
          (lambda (label)
            (check (member (car label) (chip-names temperature-root)))
            (check (= 3 (length label)))
            (let ([degrees (metrics-test/latest:latest-value sensors:temperature label)])
              (check (flonum? degrees))
              (check (<= -273.15 degrees 1000))))
          labels))))
  (options:unset! sensors:sys-root))

(test "on this machine there is no battery, so no battery series, and the source does not fail"
  (sampler-test:wanting sensors:batteries 5
    (lambda ()
      (check-equal? #f (sampler:failure sensors:batteries))
      (check-equal? '() (metrics:label-sets sensors:battery-charge)))))

;; The label sets recorded at the source's last reading: a series of an
;; earlier root keeps its points.
(define (last-reading metric)
  (let ([time (sampler:last-time sensors:hwmon)])
    (filter (lambda (labels)
              (let ([point (metrics:latest metric labels)])
                (and point (= (car point) time))))
      (metrics:label-sets metric))))

(if (exists (lambda (name) (member name '("coretemp" "k10temp")))
            (if (file-directory? "/sys/class/hwmon") (chip-names "/sys") '()))
    (test "on this machine the processor has a package temperature"
      (sampler-test:wanting sensors:hwmon 3600
        (lambda ()
          (let ([packages (last-reading sensors:cpu-temperature)])
            (check (pair? packages))
            (for-each (lambda (labels)
                        (check (<= -50 (metrics-test/latest:latest-value sensors:cpu-temperature labels) 150)))
              packages)))))
    (test-runner:skip-test "on this machine the processor has a package temperature" "no coretemp or k10temp sensor"))

(options:set! sensors:sys-root sys)

(test "a k10temp chip's Tctl is its package's temperature"
  (sampler-test:wanting sensors:hwmon 3600
    (lambda ()
      (let ([tctl '("k10temp" "0000:00:18.3" "Tctl")])
        (check-equal? (list tctl) (last-reading sensors:cpu-temperature))
        (check-equal? (metrics-test/latest:latest-value sensors:temperature tctl)
          (metrics-test/latest:latest-value sensors:cpu-temperature tctl))))))

(test "a k10temp chip's Tdie is taken over its Tctl"
  (let ([tdie (sampler-test:scratch "sys-tdie")])
    (sampler-test:copy-tree! sys tdie)
    (sampler-test:write-text! (string-append tdie "/class/hwmon/hwmon3/temp2_label") "Tdie\n")
    (sampler-test:write-text! (string-append tdie "/class/hwmon/hwmon3/temp2_input") "41000\n")
    (options:set! sensors:sys-root tdie)
    (sampler-test:wanting sensors:hwmon 3600
      (lambda ()
        (check-equal? '(("k10temp" "0000:00:18.3" "Tdie")) (last-reading sensors:cpu-temperature))))))

;; Written from Linux's Documentation/hwmon/coretemp.rst, since the
;; machine has no Intel processor.
(test "a coretemp chip's package sensor is its package's temperature, and a core's is not"
  (let ([intel (sampler-test:scratch "sys-intel")])
    (for-each (lambda (folder) (mkdir (string-append intel folder))) '("" "/class" "/class/hwmon" "/class/hwmon/hwmon0"))
    (for-each (lambda (file) (sampler-test:write-text! (string-append intel "/class/hwmon/hwmon0/" (car file)) (cdr file)))
      '(("name" . "coretemp\n") ("temp1_label" . "Package id 0\n") ("temp1_input" . "55000\n")
        ("temp2_label" . "Core 0\n") ("temp2_input" . "50000\n")))
    (options:set! sensors:sys-root intel)
    (sampler-test:wanting sensors:hwmon 3600
      (lambda ()
        (check-equal? '(("coretemp" #f "Package id 0")) (last-reading sensors:cpu-temperature))
        (check-equal? 55.0 (metrics-test/latest:latest-value sensors:cpu-temperature '("coretemp" #f "Package id 0")))))))

(options:set! sensors:sys-root sys)

(test "limits and alarms are recorded with the reading, each limit a metric of its own"
  (sampler-test:wanting sensors:hwmon 3600
    (lambda ()
      (let ([composite '("nvme" "nvme0" "Composite")])
        (check-equal? 84.85 (metrics-test/latest:latest-value sensors:temperature-crit composite))
        (check-equal? 0.0 (metrics-test/latest:latest-value sensors:sensor-alarm composite))
        (check (metrics-test/latest:latest-value sensors:temperature-max composite))
        (check-equal? #f (metrics:latest sensors:temperature-crit '("k10temp" "0000:00:18.3" "Tctl"))))
      (check-equal? 29.12 (metrics-test/latest:latest-value sensors:power '("amdgpu" "0000:c5:00.0" "PPT")))
      (check-equal? 1.297 (metrics-test/latest:latest-value sensors:voltage '("amdgpu" "0000:c5:00.0" "vddgfx")))
      (check (metrics-test/latest:latest-value sensors:temperature '("acpitz" "thermal_zone0" "temp1"))))))

;; nvme0's second temperature's file becomes a link to nothing, as a file
;; a chip has stopped giving reads; amdgpu's power sensor gains lower
;; limits, which this machine's chip has not.
(define altered
  (let ([to (sampler-test:scratch "sys-altered")])
    (sampler-test:copy-tree! sys to)
    (sampler-test:point! (string-append to "/class/hwmon/hwmon1/temp2_input") "missing")
    (sampler-test:write-text! (string-append to "/class/hwmon/hwmon5/power1_min") "5000000\n")
    (sampler-test:write-text! (string-append to "/class/hwmon/hwmon5/power1_lcrit") "1000000\n")
    to))

(define (recorded-at? m labels time)
  (let ([p (metrics:latest m labels)]) (and p (= (car p) time))))

(test "a sensor whose value cannot be read records nothing that reading, and the others are recorded"
  (options:set! sensors:sys-root altered)
  (sampler-test:wanting sensors:hwmon 3600
    (lambda ()
      (let ([time (sampler:last-time sensors:hwmon)])
        (check (recorded-at? sensors:temperature '("nvme" "nvme0" "Composite") time))
        (check (not (recorded-at? sensors:temperature '("nvme" "nvme0" "Sensor 1") time)))
        (check (recorded-at? sensors:temperature-max '("nvme" "nvme0" "Sensor 1") time))))))

(test "a power sensor's lower limits are recorded as metrics of their own"
  (sampler-test:wanting sensors:hwmon 3600
    (lambda ()
      (check-equal? 5.0 (metrics-test/latest:latest-value sensors:power-min '("amdgpu" "0000:c5:00.0" "PPT")))
      (check-equal? 1.0 (metrics-test/latest:latest-value sensors:power-lcrit '("amdgpu" "0000:c5:00.0" "PPT"))))))

(test "a battery that discharges: unplugged, with its charge and the seconds left"
  (options:set! sensors:sys-root (fixture "battery"))
  (sampler-test:wanting sensors:batteries 3600
    (lambda ()
      (check-equal? 0.0 (metrics-test/latest:latest-value sensors:battery-plugged '("BAT0")))
      (check-equal? 14400.0 (metrics-test/latest:latest-value sensors:battery-seconds-left '("BAT0")))
      (check-equal? 0.8 (metrics-test/latest:latest-value sensors:battery-charge '("BAT0")))
      (check-equal? 0.0 (metrics-test/latest:latest-value sensors:battery-charging '("BAT0")))
      (check-equal? 144000.0 (metrics-test/latest:latest-value sensors:battery-energy '("BAT0")))
      (check-equal? 10.0 (metrics-test/latest:latest-value sensors:battery-power '("BAT0"))))))

(test "a mains supply online makes the battery plugged, and no seconds left are recorded"
  (options:set! sensors:sys-root (fixture "mains"))
  (sampler-test:wanting sensors:batteries 3600
    (lambda ()
      (let ([plugged (metrics:latest sensors:battery-plugged '("BAT0"))])
        (check-equal? 1.0 (cdr plugged))
        (check (> (car plugged) (car (metrics:latest sensors:battery-seconds-left '("BAT0")))))))))

(options:unset! sensors:sys-root)
