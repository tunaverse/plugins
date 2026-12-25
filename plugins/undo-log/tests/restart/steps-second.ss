#!tuna
(import (tuna) (options) (files) (undo) (undo-log-test logs) (undo-log-test steps))

;; undo-log attaches to buffers open before it loads.
(define path (undo-log-test/logs:home-path "s.txt"))
(define late? (list-ref (call-with-input-file (undo-log-test/logs:home-path "steps") read) 4))
(when late? (files:visit path))

(import (undo-log))
(options:set! undo-log:keep-log? (lambda (path) #t))

(define b (files:visit path))
(undo:history b)
(undo-log-test/steps:write-session! b (undo-log-test/logs:home-path "next"))
(exit)
