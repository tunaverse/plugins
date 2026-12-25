#!tuna
(import (tuna) (test) (program-requests))

(test "a kind of request's launcher is in XDG_CACHE_HOME"
  (check-equal? (string-append (getenv "XDG_CACHE_HOME") "/tuna/request-probe")
    (program-requests:launcher
      (program-requests:define-kind "probe" '() (lambda (request) "") (lambda (request) (void))))))
