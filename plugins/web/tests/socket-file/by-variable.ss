#!tuna
(import (tuna) (test-runner) (web))

(spawn-task
  (lambda (restore)
    (test-runner:wait-for-batch)
    (test-runner:wait-for-batch)
    (printf "~s\n" (list (web:socket-file) (file-exists? "app.sock" #f) (web:url)))
    (exit 0)))
