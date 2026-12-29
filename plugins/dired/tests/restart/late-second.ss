#!tuna
(import (tuna) (test) (test-runner) (timers) (buffers) (views) (dired) (dired-test) (test-remote) (paths))

(define released #f)

(advice-add! dired:visit
  (lambda (next path)
    (unless (string=? (paths:computer path) "/")
      (test-runner:wait-until (lambda () released)))
    (next path)))

(define idled #f)

(test "another computer's folder listed after the first idle keeps its place in a window's history"
  (let-values ([(name point) (apply values (call-with-input-file "left" read))])
    (test-runner:wait-until (lambda () (views:buffer (dired-test:view))))
    (timers:set-idle! #t)
    (timers:run-when-idle 2 (lambda () (set! idled #t)))
    (test-runner:wait-until (lambda () idled))
    (timers:set-idle! #f)
    (check-equal? #f (buffers:find name))
    (set! released #t)
    (test-runner:wait-until (lambda () (buffers:find name)))
    (let ([far (buffers:find name)] [v (dired-test:view)])
      (check-equal? (list far) (views:previous-buffers v))
      (views:previous-buffer! v)
      (check (eq? far (views:buffer v)))
      (check-equal? point (views:point v)))))
