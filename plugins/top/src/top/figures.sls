(library (top figures)
  (export byte-size short-byte-size bytes-text rate-text short-bytes-text percent-text shown-percent share-text
          small-share-text count-text duration-text uptime-text frequency-text degrees-text watts-text decimal-text
          processor-name rate-scale rate-scale-text)
  (import (chezscheme))

  (define units '#("B" "KiB" "MiB" "GiB" "TiB" "PiB" "EiB"))

  (define last-unit (fx- (vector-length units) 1))

  (define (rounded-to v places)
    (let ([scale (expt 10 places)]) (/ (round (* v scale)) scale)))

  ;; SIZE as the figure that shows it, with PLACES-OF its value's decimal
  ;; places, and its unit. A figure keeps to three digits, so 1000 KiB is
  ;; 0.98 MiB.
  (define (byte-size size places-of)
    (let loop ([v (max 0 (exact (round size)))] [unit 0])
      (let ([shown (rounded-to v (if (fx= unit 0) 0 (places-of v)))])
        (if (and (>= shown 1000) (fx< unit last-unit))
            (loop (/ v 1024) (fx+ unit 1))
            (values shown (if (fx= unit 0) 0 (places-of shown)) unit)))))

  (define (long-places v) (cond [(< v 10) 2] [(< v 100) 1] [else 0]))

  (define (short-places v) (if (< v 10) 1 0))

  (define (decimal-text v places)
    (let* ([scale (expt 10 places)] [n (exact (round (* v scale)))] [digits (number->string (abs n))]
           [digits (string-append (make-string (fxmax 0 (fx- (fx+ places 1) (string-length digits))) #\0) digits)]
           [point (fx- (string-length digits) places)])
      (string-append (if (< n 0) "-" "") (substring digits 0 point)
                     (if (fx= places 0) "" ".") (substring digits point (string-length digits)))))

  (define (bytes-text size)
    (let-values ([(v places unit) (byte-size size long-places)])
      (string-append (decimal-text v places) " " (vector-ref units unit))))

  (define (rate-text rate) (string-append (bytes-text rate) "/s"))

  (define (short-bytes-text size)
    (let-values ([(v places unit) (byte-size size short-places)])
      (string-append (decimal-text v places) (substring (vector-ref units unit) 0 1))))

  ;; The bytes that short-bytes-text's figure stands for, to sort by what
  ;; is shown.
  (define (short-byte-size size)
    (let-values ([(v places unit) (byte-size size short-places)])
      (* v (expt 1024 unit))))

  (define (percent-text share) (string-append (decimal-text (* 100 share) 0) "%"))

  ;; The percentage that shows SHARE, to sort by what is shown.
  (define (shown-percent share)
    (let ([tenths (/ (round (* 1000 share)) 10)]) (if (< tenths 100) tenths (round (* 100 share)))))

  (define (share-text share)
    (let ([percent (shown-percent share)]) (decimal-text percent (if (< percent 100) 1 0))))

  (define (small-share-text share)
    (let ([percent (* 100 share)])
      (cond
        [(< percent 0.05) "0%"]
        [(< percent 9.95) (string-append (decimal-text percent 1) "%")]
        [else (string-append (decimal-text percent 0) "%")])))

  (define (count-text n) (if (< n 10000) (number->string n) (string-append (decimal-text (/ n 1000) 0) "K")))

  (define (two-digits n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))

  (define (clock-text seconds seconds?)
    (let* ([s (exact (floor seconds))] [minutes (format "~a:~a" (two-digits (quotient s 3600)) (two-digits (quotient (remainder s 3600) 60)))])
      (if seconds? (string-append minutes ":" (two-digits (remainder s 60))) minutes)))

  (define (days-text seconds seconds?)
    (let-values ([(days rest) (div-and-mod (exact (floor seconds)) 86400)])
      (if (> days 0) (format "~ad ~a" days (clock-text rest #f)) (clock-text rest seconds?))))

  (define (duration-text seconds) (days-text seconds #t))

  (define (uptime-text seconds) (days-text seconds #f))

  (define (frequency-text hertz)
    (if (< hertz 999.5e6)
        (string-append (decimal-text (/ hertz 1e6) 0) " MHz")
        (string-append (decimal-text (/ hertz 1e9) 1) " GHz")))

  (define (degrees-text celsius) (string-append (decimal-text celsius 0) "\x202F;°C"))

  (define (watts-text watts) (string-append (decimal-text watts (cond [(< watts 9.995) 2] [(< watts 99.95) 1] [else 0])) "\x202F;W"))

  (define (words text)
    (let loop ([chars (string->list text)] [word '()] [found '()])
      (let ([found* (if (null? word) found (cons (list->string (reverse word)) found))])
        (cond
          [(null? chars) (reverse found*)]
          [(char=? (car chars) #\space) (loop (cdr chars) '() found*)]
          [else (loop (cdr chars) (cons (car chars) word) found)]))))

  (define makers '("AMD" "Intel(R)" "Intel" "Genuine"))

  (define fillers '("CPU" "Processor" "processor" "APU"))

  (define (core-count? word)
    (let ([n (string-length word)])
      (and (fx> n 5) (string=? "-Core" (substring word (fx- n 5) n)))))

  (define (without-marks word)
    (let loop ([marks '("(R)" "(TM)" "(tm)")] [word word])
      (if (null? marks)
          word
          (loop (cdr marks)
                (let ([n (fx- (string-length word) (string-length (car marks)))])
                  (if (and (fx>= n 0) (string=? (car marks) (substring word n (string-length word)))) (substring word 0 n) word))))))

  ;; The kernel's name for a processor names its maker, its core count,
  ;; its base frequency and its graphics too, which are shown elsewhere or
  ;; not at all.
  (define (processor-name model)
    (let loop ([ws (words model)] [kept '()])
      (cond
        [(or (null? ws) (member (car ws) '("w/" "with" "@")))
         (if (null? kept) model (fold-left (lambda (text w) (string-append text " " w)) (car (last-pair kept)) (cdr (reverse kept))))]
        [(or (member (car ws) makers) (member (car ws) fillers) (core-count? (car ws))) (loop (cdr ws) kept)]
        [else (loop (cdr ws) (cons (without-marks (car ws)) kept))])))

  (define scale-steps '(1 3/2 2 3 4 5 6 8 10 15 20 30 40 50 60 80 100 150 200 300 400 500 600 800 1000))

  ;; The top of a graph of bytes per second whose highest is PEAK, a round
  ;; number of a unit, and that unit.
  (define (rate-scale peak)
    (let loop ([unit 1])
      (if (and (>= peak (* 1000 (expt 1024 unit))) (< unit 4))
          (loop (+ unit 1))
          (let ([step (or (find (lambda (step) (<= peak (* step (expt 1024 unit)))) scale-steps) 1000)])
            (values (* step (expt 1024 unit)) unit)))))

  (define (rate-scale-text top unit)
    (let* ([v (/ top (expt 1024 unit))] [places (find (lambda (places) (integer? (* v (expt 10 places)))) '(0 1 2 3))])
      (string-append (decimal-text v (or places 3)) (substring (vector-ref units unit) 0 1)))))
