#!tuna
(import (tuna) (test) (test-runner))

(test "the list's view, order and columns are as they were after a restart"
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") "/restarted"))])
        (check-equal? "" errors)
        (check-equal? 0 status)))
    '("saved/first.ss" "saved/second.ss")))
