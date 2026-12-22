(import (tuna) (test) (test-runner) (acp-chat))

(test "after a restart a chat whose turn was cut off has failed, and the others are as they were"
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") "/restarted"))])
        (check-equal? "" errors)
        (check-equal? 0 status)))
    '("agents-restart/first.ss" "agents-restart/second.ss" "agents-restart/third.ss")))
