#!tuna
(import (tuna) (test-runner) (files) (files-test session) (test-remote))

(test-runner:wait-until (lambda () (file-exists? (files-test/session:home-path "events"))))
(test-runner:wait-for-batch)
(exit)
