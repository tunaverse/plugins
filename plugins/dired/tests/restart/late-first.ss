#!tuna
(import (buffers) (views) (layout) (dired) (dired-test) (test-remote))

(for-each (lambda (name) (dired-test:touch! name "x\n")) '("far/a.txt" "far/b.txt" "near/c.txt"))

(define far (dired:visit (test-remote:there (dired-test:home-path "far"))))

(layout:switch-to-buffer far)
(dired-test:goto! "b.txt")

(call-with-output-file "left" (lambda (p) (write (list (buffers:name far) (views:point (dired-test:view))) p)) 'replace)

(layout:switch-to-buffer (dired:visit "~/near"))
