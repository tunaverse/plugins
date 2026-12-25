#!tuna
(import (tuna) (test-runner) (tables) (jobs) (files) (files-test session))

(tables:set! jobs:computers "away" (lambda (name job on-value on-end) (values (lambda (v age on-lost) (void)) void void)))

(test-runner:wait-until (lambda () (files:buffer-visiting (files-test/session:home-path "a.txt"))))
(files-test/session:note! "opened here")
(exit)
