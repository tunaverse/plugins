#!tuna
(import (test) (test-runner))

(test "a list keeps its scope over a restart, one that the configuration has no more excepted"
  (let ([home (string-append (getenv "HOME") "/restarted")])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      '("restart/first.ss" "restart/second.ss" "restart/third.ss"))))
