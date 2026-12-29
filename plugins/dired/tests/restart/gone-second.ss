#!tuna
(import (tuna) (test) (test-runner) (buffers) (views) (dired) (dired-test) (test-remote))

(test "the window shows another buffer, not nothing"
  (test-runner:wait-until (lambda () (views:buffer (dired-test:view))))
  (check (views:buffer (dired-test:view))))
