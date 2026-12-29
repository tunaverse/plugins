#!tuna
(import (layout) (dired) (dired-test) (test-remote))

(for-each (lambda (name) (dired-test:touch! name "x\n")) '("far/a.txt" "near/c.txt"))

(layout:switch-to-buffer (dired:visit "~/near"))
(layout:switch-to-buffer (dired:visit (test-remote:there (dired-test:home-path "far"))))
