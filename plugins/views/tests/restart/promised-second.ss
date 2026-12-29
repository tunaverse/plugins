#!tuna
(import (tuna) (test) (test-runner) (views) (buffers) (timers) (views-test session))

(define notes (views-test/session:make-notes!))
(define v (views-test/session:atom-view (views-test/session:make-host!)))

(define idled #f)

(define (made name)
  (let ([b (buffers:make name "one\ntwo\nthree\n")])
    (list (and (memq b (views:previous-buffers v)) #t) (views:last-point b))))

(buffers:promise! "*made-late*")
(buffers:promise! "*withdrawn*")

(test "after the first idle, a promised name's buffer takes its history and last point; one not promised, or withdrawn, takes neither"
  (timers:set-idle! #t)
  (timers:run-when-idle 2 (lambda () (set! idled #t)))
  (test-runner:wait-until (lambda () idled))
  (timers:set-idle! #f)
  (check-equal? '(#f #f) (made "*unpromised*"))
  (buffers:withdraw-promise! "*withdrawn*")
  (check-equal? '(#f #f) (made "*withdrawn*"))
  (check-equal? '(#t 4) (made "*made-late*")))
