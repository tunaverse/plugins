#!tuna
(import (tuna) (test) (test-runner) (acp))

(test "after a restart a chat whose turn was cut off has failed, and the others are as they were"
  (for-each
    (lambda (file)
      (let-values ([(status errors) (test-runner:run-file file (string-append (getenv "HOME") "/restarted"))])
        (check-equal? "" errors)
        (check-equal? 0 status)))
    '("chat-agents-restart/first.ss" "chat-agents-restart/second.ss" "chat-agents-restart/third.ss")))
