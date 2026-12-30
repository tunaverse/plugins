#!tuna
(import (tuna) (test) (test-runner) (calendar) (calendar store) (calendar sync) (calendar caldav)
        (calendar-test server) (calendar-test account) (calendar-test events) (calendar-test sides))

(putenv "TZ" "Europe/London")

(define (read-file name)
  (call-with-input-file (string-append (getenv "HOME") "/" name) read))

(define server (calendar-test/server:attach (read-file "port")))
(calendar-test/sides:attach! server)

(define (no-push next) (void))
(advice-add! calendar/sync:%schedule-push! no-push)

;; The request and the side of it at which this Tuna is killed.
(define at (read-file "at"))
(define where (read-file "where"))
(define made 0)
(define counting? #f)

(advice-add! calendar/caldav:send-request
  (lambda (next . arguments)
    (when counting? (set! made (+ made 1)))
    (when (and counting? (= made at) (eq? where 'before)) (calendar-test/events:die!))
    (call-with-values (lambda () (apply next arguments))
      (lambda results
        (when (and counting? (= made at) (eq? where 'after)) (calendar-test/events:die!))
        (apply values results)))))

(test "a Tuna killed while it sends"
  (calendar/store:open!)
  (calendar-test/account:add! server)
  (calendar-test/account:sync!)
  (calendar-test/sides:make! "New" 3 13 9)
  (calendar-test/sides:rename! "Change me" "Changed")
  (calendar-test/sides:delete! "Delete me")
  (calendar-test/sides:server-change! "Elsewhere" "SUMMARY" "SUMMARY:Changed there")
  (set! counting? #t)
  (calendar-test/account:sync!))
