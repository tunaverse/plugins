#!tuna
(import (tuna) (options) (files) (undo-log) (undo-log-test logs) (undo-log-test steps))

(options:set! undo-log:keep-log? (lambda (path) #t))

(define b (files:visit (undo-log-test/logs:home-path "s.txt")))
(undo-log-test/steps:write-session! b (undo-log-test/logs:home-path "next"))
(exit)
