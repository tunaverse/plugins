#!tuna
(plugin program-requests-test)
(import (program-requests))

(define kind (program-requests:define-kind "second" '() (lambda (request) #f) program-requests:refuse!))
