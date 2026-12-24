#!tuna
(plugin profiler-test)
(import (jobs) (timings))

(define (work n) (* n 2))

(define (inner n) (work n))

(define (outer n) (+ 1 (inner n)))

(define (spin ms)
  (let ([end (+ (real-time) ms)])
    (let ([turns (let loop ([i 0]) (if (< (real-time) end) (loop (+ i 1)) i))])
      turns)))

(define (paused-timing receive)
  (timings:with "paused" (suspend receive)))

(define (paused-call receive)
  (suspend receive)
  (timings:with "after" 1))

(jobs:define-worker (echo input emit) (emit input))

(jobs:define-disk-worker (echo-name name input emit) (emit name))

(jobs:define-worker (echoes input emit receive)
  (let loop ([v input])
    (emit v)
    (loop (receive))))
