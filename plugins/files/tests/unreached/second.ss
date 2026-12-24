#!tuna
(import (tuna) (test-runner) (files) (files-test session))

(test-runner:wait-until (lambda () (file-exists? (files-test/session:home-path "events"))))
(exit)
