#!tuna
(import (tuna) (test) (test-runner) (server-test))

;; A zone with daylight saving, for the whole process and the clients it
;; starts: libc reads TZ again only in tzset, and Chez's own dates, which
;; these tests compare with, come from libc.
(putenv "TZ" "America/New_York")
(load-shared-object #f)
((foreign-procedure "tzset" () void))

(server-test:use-own-runtime-folder!)

(define (now) (time-second (current-time 'time-utc)))

(define before (now))

(import (server))

(define after (now))

(test-runner:wait-until (lambda () (server:address)))

(define (local-text seconds)
  (let ([d (time-utc->date (make-time 'time-utc 0 seconds))])
    (format "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d" (date-year d) (date-month d) (date-day d) (date-hour d)
      (date-minute d) (date-second d))))

(define (index-of text part)
  (let ([n (string-length text)] [m (string-length part)])
    (let loop ([i 0])
      (and (<= (+ i m) n) (if (string=? (substring text i (+ i m)) part) i (loop (+ i 1)))))))

(test "--list gives when each Tuna started in the local zone, to the second"
  (let-values ([(status output errors) (server-test:remote '("--list"))])
    (let* ([ours (format "\n~a\t" (get-process-id))] [at (+ (index-of output ours) (string-length ours))])
      (check (member (substring output at (+ at 19))
                     (map (lambda (i) (local-text (+ before i))) (iota (+ (- after before) 1))))))))
