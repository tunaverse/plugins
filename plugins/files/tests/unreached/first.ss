#!tuna
(import (tuna) (test-runner) (files) (files-test session) (test-remote))

(test-runner:join
  (spawn-task (lambda (restore)
                (files:visit (test-remote:there (files-test/session:home-path "a.txt")))
                (files-test/session:note! "opened"))))
(exit)
