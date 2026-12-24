#!tuna
(import (test) (test-runner))
(import (file-tree) (test-browser))

(test "the file being edited is in sight after a restart, though the folders open above it are read after it is revealed"
  (let ([home (string-append (getenv "HOME") "/shown")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? "" errors)
          (check-equal? 0 status)))
      '("restart/shown-first.ss" "restart/shown-second.ss"))))
