#!tuna
(import (tuna) (test-user) (buffers) (files) (undo-log-test session) (undo-log-test logs))

(define path (undo-log-test/session:home-path "f.txt"))
(undo-log-test/logs:write-text! path "start\n")
(define f (files:visit path))
(buffers:replace! f 1 1 "a ")
(test-user:settle)
(undo-log-test/logs:logged-kinds path 4)
(chmod (undo-log-test/logs:log-of path) #o400)
(chmod (path-parent (undo-log-test/logs:log-of path)) #o500)
(buffers:replace! f 1 1 "b ")
(exit)
