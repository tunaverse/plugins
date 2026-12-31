#!tuna
(import (tuna) (test) (echo-area) (buffers) (document) (activities-fit) (activities-garmin) (activities-garmin sync)
        (activities-garmin-test server))

(define server (activities-garmin-test/server:attach (string->number (getenv "GARMIN_PORT"))))

(test "the next start asks nothing and says nothing"
  (options:set! activities-garmin/sync:host (activities-garmin-test/server:host server))
  (activities-garmin/sync:start!)
  (activities-garmin/sync:wait!)
  (check-equal? #t (cdr (assq 'refused (activities-garmin/sync:status))))
  (check-equal? '() (activities-garmin-test/server:requests server))
  (let ([b (buffers:find "*Messages*")])
    (check-equal? #f
      (and b
           (let* ([doc (buffers:document b)] [text (document:text doc 0 (document:length doc))])
             (let loop ([i 0])
               (and (<= (+ i 7) (string-length text))
                    (or (string=? "refused" (substring text i (+ i 7))) (loop (+ i 1))))))))))
