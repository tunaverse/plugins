#!tuna
(plugin (calendar-test cuts))
(import (calendar store) (calendar sync) (calendar-test server) (calendar-test sides) (test) (test-runner) (test-user))


(define (mixed!)
  (calendar-test/sides:with-sent! '(("Change me" . 10) ("Delete me" . 11) ("Elsewhere" . 12)))
  (calendar-test/sides:make! "New" 3 13 9)
  (calendar-test/sides:rename! "Change me" "Changed")
  (calendar-test/sides:delete! "Delete me")
  (calendar-test/sides:server-change! "Elsewhere" "SUMMARY" "SUMMARY:Changed there")
  (calendar-test/sides:clear!))

(define (settle!)
  (calendar-test/sides:mode! "cut" "")
  (calendar-test/server:up! (calendar-test/sides:server))
  (calendar-test/sides:sync!)
  (calendar-test/sides:sync!))

;; Each request of a sync that sends a new event, a change and a delete, and
;; takes a change made elsewhere, is cut in turn.
(define (cuts where renames?)
  (let loop ([n 1])
    (mixed!)
    (when renames? (calendar-test/sides:mode! "rename" "1"))
    (calendar-test/sides:mode! "cut" (format "~a:~a" n where))
    (calendar-test/sides:sync!)
    (let ([reached? (>= (length (calendar-test/sides:log)) n)])
      (settle!)
      (calendar-test/sides:mode! "rename" "")
      (let ([outcome (list n (calendar-test/sides:server-titles) (calendar-test/sides:titles) (calendar-test/sides:agreement (calendar-test/sides:server)))])
        (unless (equal? (cdr outcome) '(("Changed" "Changed there" "New") ("Changed" "Changed there" "New") #t))
          (check-equal? (list n '("Changed" "Changed there" "New") '("Changed" "Changed there" "New") #t) outcome)))
      (when (and reached? (< n 40))
        (loop (+ n 1))))))


(define (%titles-at-end n expected)
  (let ([outcome (list n (calendar-test/sides:server-titles) (calendar-test/sides:titles)
                   (calendar-test/sides:agreement (calendar-test/sides:server)))])
    (unless (equal? (cdr outcome) (list expected expected #t))
      (check-equal? (list n expected expected #t) outcome))))

;; Each request in turn is answered wrongly, WHERE saying how. What is then
;; refused is sent again, as R does.
(define (wrongs where)
  (let loop ([n 1])
    (mixed!)
    (calendar-test/sides:mode! "cut" (format "~a:~a" n where))
    ;; A run that fails on such an answer may report it.
    (test-runner:reports-during calendar-test/sides:sync! 0)
    (let ([reached? (>= (length (calendar-test/sides:log)) n)])
      (calendar-test/sides:mode! "cut" "")
      (calendar-test/sides:sync!)
      (for-each calendar/store:send-again! (calendar/store:not-sent))
      (calendar-test/sides:sync!)
      (%titles-at-end n '("Changed" "Changed there" "New"))
      (when (and reached? (< n 40))
        (loop (+ n 1))))))

;; The answer to each request in turn comes late, and the user changes two of
;; the events while it is on its way.
(define (lates)
  (let loop ([n 1])
    (mixed!)
    (calendar-test/sides:mode! "cut" (format "~a:late" n))
    (calendar/sync:run-now!)
    (test-runner:wait-until
      (lambda ()
        (test-user:settle)
        (or (calendar-test/server:held? (calendar-test/sides:server)) (not (calendar/sync:running?)))))
    (let ([held? (calendar-test/server:held? (calendar-test/sides:server))])
      (calendar-test/sides:rename! "Changed" "Changed again")
      (calendar-test/sides:rename! "New" "Newer")
      (calendar-test/server:release! (calendar-test/sides:server))
      (test-runner:wait-until (lambda () (test-user:settle) (not (calendar/sync:running?))))
      (calendar-test/sides:mode! "cut" "")
      (calendar-test/sides:sync!)
      (calendar-test/sides:sync!)
      (%titles-at-end n '("Changed again" "Changed there" "Newer"))
      (when (and held? (< n 40))
        (loop (+ n 1))))))
