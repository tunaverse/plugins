#!tuna
(import (tuna) (test) (acp client) (acp-test) (acp-test fake))

;; 02:30 on 8 March 2026, the first time below as a wall time, is in this
;; zone's spring-forward gap.
(putenv "TZ" "America/New_York")

(acp-test:use-fake!)

(define home (getenv "HOME"))

(define cwd
  (let ([s (acp-test:started home)])
    (acp/client:close! s)
    (car (call-with-input-file (format "~a/sessions/~a.meta" (acp-test/fake:folder) (acp/client:session-id s)) read))))

;; The stand-in agent gives the third item of a session's meta file as its
;; updatedAt.
(define (updated! id text)
  (call-with-output-file (format "~a/sessions/~a.meta" (acp-test/fake:folder) id)
    (lambda (p) (write (list cwd #f text) p))))

(define (updated id)
  (let ([t (acp/client:saved-session-updated (find (lambda (v) (equal? id (acp/client:saved-session-id v))) (acp/client:saved-sessions 'fake home)))])
    (and t (list (time-second t) (time-nanosecond t)))))

(updated! "zulu-in-gap" "2026-03-08T02:30:00Z")
(updated! "offset-and-fraction" "2026-03-08T02:30:00.250-05:00")
(updated! "east-of-utc" "2026-12-16T09:53:50+01:00")
(updated! "not-a-time" "yesterday")
(updated! "no-time" 'null)

(test "a saved session's updatedAt is read as RFC 3339, with its offset and fraction, whatever the local zone's daylight saving"
  (check-equal? '((1772937000 0) (1772955000 250000000) (1797411230 0) #f #f)
    (map updated '("zulu-in-gap" "offset-and-fraction" "east-of-utc" "not-a-time" "no-time"))))
