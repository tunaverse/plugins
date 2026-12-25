#!tuna
(plugin (top readings))
(import (sampler) (metrics) (machine) (sensors) (system-processes) (timers) (hooks) (top graph) (top rows))

(define %self (current-owner))

(define (%sources-of section)
  (case section
    [(cpu) (list machine:cpu machine:cpufreq machine:load machine:uptime machine:gpu sensors:hwmon sensors:batteries)]
    [(gpu) (list machine:gpu sensors:hwmon)]
    [(memory) (list machine:memory)]
    [(disks) (list machine:disks machine:file-systems)]
    [(network) (list machine:network)]
    ;; A share of the whole machine needs the count of its processors.
    [(processes) (list system-processes:source machine:cpu)]))

;; Reading each process takes some hundred milliseconds, sensors answer
;; slowly, and the rest changes slowly.
(define (%least-interval source)
  (cond
    [(eq? source system-processes:source) 1/2]
    [(memq source (list machine:cpufreq machine:load machine:uptime machine:file-systems sensors:hwmon sensors:batteries)) 1]
    [else 0]))

(define %wanted '())

;; Those of them read as often as asked for, which a screen waits for. A
;; file system whose server is gone can hold its reading for ever, so
;; nothing waits for that.
(define %awaited '())

(define (%union lists)
  (fold-left (lambda (all l) (fold-left (lambda (all s) (if (memq s all) all (cons s all))) all l)) '() lists))

;; A rate is the difference of two readings, so the second is taken soon
;; rather than an interval later.
(define (%read-again-soon! reading-again)
  (timers:run-after 1/2 (lambda () (reading-again) (read-now!))))

(define (want! sections interval reading-again)
  "Reads what SECTIONS show every INTERVAL seconds, processes and sensors no more often than they can be, and nothing else. What was not read before is read twice at first, and READING-AGAIN called before the second."
  (call-as-owner %self
    (lambda ()
      (let* ([sources (%union (map %sources-of sections))] [new? (exists (lambda (s) (not (memq s %wanted))) sources)])
        (for-each (lambda (s) (unless (memq s sources) (sampler:unwant s))) %wanted)
        (set! %wanted sources)
        (set! %awaited (filter (lambda (s) (and (<= (%least-interval s) interval) (not (eq? s machine:file-systems)))) sources))
        (for-each (lambda (s) (sampler:want s (max interval (%least-interval s)))) sources)
        (when new? (%read-again-soon! reading-again))))))

(define (wanted? source) (and (memq source %wanted) #t))

(define (under-way?)
  "Whether a reading a screen waits for has started and not ended."
  (exists sampler:reading? %awaited))

(define (read-now!)
  "Takes each wanted reading at once."
  (for-each sampler:read-now! %wanted))

;; A moment is the time of each source's last reading, so what is shown
;; can be taken again as it was then.
(define (moment)
  (fold-left (lambda (times s) (let ([t (sampler:last-time s)]) (if t (cons (cons s (inexact t)) times) times))) '() %wanted))

;; Sources are read at times of their own, and one that others want too may
;; be read more often than asked for here. A timer is a little early now
;; and then.
(define (due? taken interval)
  "Whether all that a screen waits for was read again since the moment TAKEN, and about INTERVAL seconds passed."
  (let ([now (moment)])
    (and (for-all (lambda (s) (or (sampler:failure s) (read-between? taken now s))) %awaited)
         (>= (abs (- (%newest now) (%newest taken))) (- interval (min 1/2 (/ interval 4)))))))

(define (read-between? before after source)
  "Whether SOURCE was read between two moments."
  (not (eqv? (%time-of before source) (%time-of after source))))

(define (%newest moment) (fold-left max 0 (map cdr moment)))

;; Readings take their slots on a grid of times, so that one a little late
;; does not move those before it.
(define %origin 0)

(define %origin-step #f)

(define (%grid-end moment step)
  (let ([now (%newest moment)])
    (unless (eqv? step %origin-step)
      (set! %origin now)
      (set! %origin-step step))
    (+ %origin (* step (round (/ (- now %origin) step))))))

(define (past-grid moment step)
  "How far MOMENT is past the end of its histories, in steps: from -1/2 to 1/2."
  (/ (- (%newest moment) (%grid-end moment step)) step))

(define (%time-of moment source) (let ([e (assq source moment)]) (and e (cdr e))))

(define (%value moment m labels)
  (let* ([at (%time-of moment (metrics:source m))] [points (if at (metrics:points m labels at at) '())])
    (and (pair? points) (cdar points))))

(define (%labels moment m)
  (filter (lambda (labels) (%value moment m labels)) (metrics:label-sets m)))

(define-record-type history (sealed #t) (fields slots step))

(define (history-seconds h) (* (history-step h) (- (vector-length (history-slots h)) lead 1)))

(define (history-peak h) (fold-left (lambda (peak v) (if v (max peak v) peak)) 0 (vector->list (history-slots h))))

(define (%history-from points breaks end step limit)
  (make-history (time-slots points breaks end step (+ lead (span-for points end step limit))) step))

(define (%history moment m labels step limit)
  (let ([at (%time-of moment (metrics:source m))])
    (if at
        (let ([from (- at (* step (+ limit lead 1)))])
          (%history-from (metrics:points m labels from at) (metrics:breaks m labels from at) (%grid-end moment step) step limit))
        (%history-from '() '() 0 step limit))))

(define %long 150)

(define %middle 90)

(define %short 60)

(define-record-type gauge (sealed #t) (fields value top history))

(define-record-type core (sealed #t) (fields label share history))

(define-record-type battery (sealed #t) (fields name charge charging? seconds-left power))

(define-record-type cpu
  (sealed #t)
  (fields model share history frequency temperature load uptime cores batteries))

(define (%fastest moment)
  (fold-left (lambda (fastest labels) (let ([v (%value moment machine:cpu-frequency labels)]) (if (and v (> v fastest)) v fastest)))
             0 (metrics:label-sets machine:cpu-frequency)))

(define (%highest moment m sets)
  (let loop ([sets sets] [highest #f] [value #f])
    (if (null? sets)
        highest
        (let ([v (%value moment m (car sets))])
          (if (and v (or (not value) (> v value))) (loop (cdr sets) (car sets) v) (loop (cdr sets) highest value))))))

;; What a chip is taken to bear when its driver gives no limit.
(define %usual-limit 95)

(define (%temperature moment m sets step)
  (let ([labels (%highest moment m sets)])
    (and labels
         (make-gauge (%value moment m labels)
                     (let ([limit (or (%value moment sensors:temperature-crit labels) (%value moment sensors:temperature-max labels))])
                       (if (and limit (< 40 limit 150)) limit %usual-limit))
                     (%history moment m labels step %middle)))))

;; No driver gives the most a chip draws, so it is taken from what it has
;; drawn.
(define (%power moment sets step)
  (let ([labels (%highest moment sensors:power sets)])
    (and labels
         (let ([history (%history moment sensors:power labels step %middle)])
           (make-gauge (%value moment sensors:power labels) (* 1.1 (max 1 (history-peak history))) history)))))

(define (%cores moment step)
  (map (lambda (labels)
         (make-core (car labels) (%value moment machine:cpu-core-usage labels) (%history moment machine:cpu-core-usage labels step %short)))
       (list-sort (lambda (a b) (< (car a) (car b))) (%labels moment machine:cpu-core-usage))))

(define (%batteries moment)
  (map (lambda (labels)
         (make-battery (car labels) (%value moment sensors:battery-charge labels) (eqv? 1.0 (%value moment sensors:battery-charging labels))
                       (%value moment sensors:battery-seconds-left labels) (%value moment sensors:battery-power labels)))
       (%labels moment sensors:battery-charge)))

(define (take-cpu moment step)
  (let ([models (%labels moment machine:cpu-model)] [fastest (%fastest moment)])
    (make-cpu (and (pair? models) (caar models))
              (%value moment machine:cpu-usage '())
              (%history moment machine:cpu-usage '() step %long)
              (and (> fastest 0) fastest)
              (%temperature moment sensors:cpu-temperature (metrics:label-sets sensors:cpu-temperature) step)
              (filter values (map (lambda (m) (%value moment m '())) (list machine:load-average-1 machine:load-average-5 machine:load-average-15)))
              (%value moment machine:time-since-boot '())
              (%cores moment step)
              (%batteries moment))))

(define (processors) (max 1 (length (metrics:label-sets machine:cpu-core-usage))))

(define-record-type gpu (sealed #t) (fields card maker share history memory temperature power))

(define %gpu-chips '(("amdgpu" . "AMD") ("radeon" . "AMD") ("nouveau" . "NVIDIA") ("i915" . "Intel") ("xe" . "Intel")))

;; A sensor names its device and a card its number, and nothing read says
;; which is which, so only a machine's one card has a temperature here.
(define (%card-sensors moment m cards)
  (let ([sets (filter (lambda (labels) (assoc (car labels) %gpu-chips)) (%labels moment m))])
    (if (and (= 1 (length cards)) (pair? sets) (for-all (lambda (l) (equal? (cadr l) (cadar sets))) sets)) sets '())))

(define (take-gpus moment step)
  (let* ([cards (%labels moment machine:gpu-busy)] [temperatures (%card-sensors moment sensors:temperature cards)])
    (map (lambda (labels)
           (let ([used (%value moment machine:gpu-memory-used labels)] [total (%value moment machine:gpu-memory-total labels)])
             (make-gpu (car labels) (and (pair? temperatures) (cdr (assoc (caar temperatures) %gpu-chips)))
                       (%value moment machine:gpu-busy labels) (%history moment machine:gpu-busy labels step %long)
                       (and used total (> total 0) (make-gauge used total (%history moment machine:gpu-memory-used labels step %middle)))
                       (%temperature moment sensors:temperature temperatures step)
                       (%power moment (%card-sensors moment sensors:power cards) step))))
         cards)))

(define-record-type memory
  (sealed #t)
  (fields total used available free swap-total swap-free available-history free-history))

(define (take-memory moment step)
  (let ([value (lambda (m) (%value moment m '()))] [history (lambda (m) (%history moment m '() step %middle))])
    (and (value machine:memory-total)
         (make-memory (value machine:memory-total) (value machine:memory-used) (value machine:memory-available)
                      (value machine:memory-free) (value machine:swap-total) (value machine:swap-free)
                      (history machine:memory-available) (history machine:memory-free)))))

(define-record-type disk
  (sealed #t)
  (fields mount size free available read write busy read-history write-history busy-history))

(define (%device-of moment mount)
  (let ([found (find (lambda (labels) (equal? (car labels) mount)) (%labels moment machine:file-system-disk))])
    (and found (cdr found))))

;; A bind mount shows its file system a second time, and df leaves it out
;; too: of the mounts of one disk the one with the shortest path stays.
(define (%without-second-mounts moment sets)
  (define (second? labels)
    (let ([device (%device-of moment (car labels))] [size (string-length (car labels))])
      (and device
           (exists (lambda (other)
                     (and (equal? device (%device-of moment (car other)))
                          (let ([other-size (string-length (car other))])
                            (or (< other-size size) (and (= other-size size) (string<? (car other) (car labels)))))))
                   sets))))
  (remp second? sets))

(define (take-disks moment step)
  (map (lambda (labels)
         (let* ([device (%device-of moment (car labels))]
                [value (lambda (m) (and device (%value moment m device)))]
                [history (lambda (m) (and device (%history moment m device step %short)))])
           (make-disk (car labels) (%value moment machine:file-system-size labels) (%value moment machine:file-system-free labels)
                      (%value moment machine:file-system-available labels)
                      (value machine:disk-read) (value machine:disk-write) (value machine:disk-busy)
                      (history machine:disk-read) (history machine:disk-write) (history machine:disk-busy))))
       (%without-second-mounts moment (%labels moment machine:file-system-size))))

;; A peak outlasts the history kept of its interface.
(define %peaks (make-hashtable equal-hash equal?))

(define (%note-peaks! source time)
  (when (eq? source machine:network)
    (for-each
      (lambda (m)
        (for-each
          (lambda (labels)
            (let ([rate (cdr (metrics:latest m labels))])
              (hashtable-update! %peaks (cons m labels) (lambda (peak) (max peak rate)) 0)))
          (metrics:label-sets m)))
      (list machine:network-receive machine:network-transmit))))

(define-record-type direction (sealed #t) (fields rate total peak history))

(define-record-type network (sealed #t) (fields interface interfaces received sent))

(define (%loopback? name) (string=? name "lo"))

(define (%carried? moment name)
  (exists (lambda (m) (> (or (%value moment m (list name)) 0) 0)) (list machine:network-receive-total machine:network-transmit-total)))

;; An interface that never carried a byte is left out while another did: a
;; machine with containers has dozens. One chosen by name stays.
(define (%interfaces moment chosen)
  (let* ([all (map car (%labels moment machine:network-receive-total))] [used (filter (lambda (name) (or (equal? name chosen) (%carried? moment name))) all)])
    (let-values ([(loopback others) (partition %loopback? (if (null? used) all used))])
      (append others loopback))))

(define (%default-interface moment names)
  (or (find (lambda (name) (eqv? 1.0 (%value moment machine:network-default-route (list name)))) names)
      (and (pair? names) (car names))))

(define (take-network moment step chosen)
  (let* ([names (%interfaces moment chosen)] [name (if (member chosen names) chosen (%default-interface moment names))])
    (define (direction rate total)
      (make-direction (%value moment rate (list name)) (%value moment total (list name))
                      (hashtable-ref %peaks (list rate name) 0) (%history moment rate (list name) step %long)))
    (make-network name names
      (and name (direction machine:network-receive machine:network-receive-total))
      (and name (direction machine:network-transmit machine:network-transmit-total)))))

;; What a process used at each reading: its shares of a core and its
;; memory, each a list, the newest first, one for each of %times. A pid's
;; lists start again with another process, and a share not known, as
;; after readings stopped for a while, is #f.
(define-record-type %use (sealed #t) (fields start shares sizes))

(define %uses (make-eqv-hashtable))

(define %times '())

(define %count 0)

;; The times of the first readings after a time without any, as while the
;; list was hidden.
(define %breaks '())

(define %missed? #f)

(define (%note-start! source time) (when (eq? source system-processes:source) (set! %missed? #t)))

(define (%note-processes!)
  (if (memq system-processes:source %wanted)
      (%note-use!)
      (set! %missed? #t)))

(define (%first n items)
  (let loop ([n n] [items items]) (if (or (= n 0) (null? items)) '() (cons (car items) (loop (- n 1) (cdr items))))))

(define (%note-use!)
  (let* ([rows (system-processes:rows)] [cut? (> %count (* 2 %long))] [uses (make-eqv-hashtable (length rows))]
         [kept (lambda (items) (if cut? (%first %long items) items))])
    (for-each
      (lambda (row)
        (let* ([pid (system-processes:row-pid row)] [start (system-processes:row-boot-start row)] [before (hashtable-ref %uses pid #f)]
               [same? (and before (eqv? (%use-start before) start))])
          (hashtable-set! uses pid
            (make-%use start (cons (system-processes:row-cpu-usage row) (if same? (kept (%use-shares before)) '()))
                       (cons (system-processes:row-rss row) (if same? (kept (%use-sizes before)) '()))))))
      rows)
    (set! %times (cons (sampler:last-time system-processes:source) (kept %times)))
    (when %missed?
      (set! %missed? #f)
      (set! %breaks (cons (car %times) %breaks)))
    (when cut?
      (let ([oldest (car (last-pair %times))]) (set! %breaks (filter (lambda (t) (>= t oldest)) %breaks))))
    (set! %count (if cut? (+ %long 1) (+ %count 1)))
    (set! %uses uses)))

(define-record-type processes (sealed #t) (fields list uses times breaks))

(define (take-processes window)
  "The processes of the last reading, each with its mean share of a core over the last WINDOW seconds."
  (let ([count (count-within %times window)] [uses %uses])
    (make-processes
      (map (lambda (row)
             (let* ([pid (system-processes:row-pid row)] [use (hashtable-ref uses pid #f)])
               (make-process pid (system-processes:row-ppid row) (system-processes:row-boot-start row) (system-processes:row-comm row)
                             (system-processes:row-args row) (system-processes:row-user row) (system-processes:row-thcount row)
                             (system-processes:row-rss row) (system-processes:row-memory-share row)
                             (and use (mean-of-first (%use-shares use) count)) row)))
           (system-processes:rows))
      uses %times %breaks)))

(define (cold?)
  "Whether no process's share is known, as after the first reading."
  (not (and (pair? %times)
            (eqv? (car %times) (sampler:last-time system-processes:source))
            (exists system-processes:row-cpu-usage (system-processes:rows)))))

(define (%use-of taken process)
  (let ([use (hashtable-ref (processes-uses taken) (process-pid process) #f)])
    (and use (eqv? (%use-start use) (process-start process)) use)))

(define (recent-shares taken process count)
  "The last COUNT shares of a core PROCESS used, oldest first, #f where none was read."
  (let ([use (%use-of taken process)]) (if use (reverse (%first count (%use-shares use))) '())))

(define (%process-history taken values moment step)
  (let loop ([values values] [times (processes-times taken)] [points '()] [breaks (processes-breaks taken)])
    (cond
      [(or (null? values) (null? times))
       (%history-from points breaks (%grid-end moment step) step %middle)]
      [(car values) (loop (cdr values) (cdr times) (cons (cons (car times) (car values)) points) breaks)]
      [else (loop (cdr values) (cdr times) points (cons (car times) breaks))])))

(define (share-history taken process moment step)
  "The shares of a core PROCESS used."
  (let ([use (%use-of taken process)]) (%process-history taken (if use (%use-shares use) '()) moment step)))

(define (memory-history taken process moment step)
  "The bytes of memory PROCESS had."
  (let ([use (%use-of taken process)]) (%process-history taken (if use (%use-sizes use) '()) moment step)))

(hooks:add! sampler:sampled %note-peaks!)
(hooks:add! sampler:started %note-start!)
(hooks:add! system-processes:updated %note-processes!)
