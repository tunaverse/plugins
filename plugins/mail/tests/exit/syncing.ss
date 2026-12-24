#!tuna
(import (tuna) (test-runner) (options) (ask) (mail sync))

(options:set! ask:message-writer (lambda (text) (void)))
(mail/sync:run)
(test-runner:wait-until (lambda () (file-exists? (string-append (getenv "HOME") "/passcmd.pid"))))
