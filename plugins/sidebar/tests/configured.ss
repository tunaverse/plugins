#!tuna
(import (test) (test-runner))

(test "a configuration that sets the sidebar's side and size and adds three items gets one sidebar there, the items in order, and keeps it across a restart"
  (let ([home (string-append (getenv "HOME") "/configured")])
    (test-runner:make-home! home "configured/init.ss")
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("configured/first.ss" "configured/second.ss"))))
