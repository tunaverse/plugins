#!tuna
(plugin timings-test)
(import (timings))

(define (summed) (timings:with "summed" (+ 1 2)))
