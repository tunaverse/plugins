#!tuna
(import (tuna) (test-runner) (files) (files-test session) (test-remote))

(test-runner:wait-until (lambda () (files:buffer-visiting (test-remote:there (files-test/session:home-path "a.txt")))))
(files-test/session:note! "reopened")
(exit)
