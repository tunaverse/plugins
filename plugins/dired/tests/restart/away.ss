#!tuna
(import (tuna) (test) (test-runner) (tables) (jobs) (buffers) (dired) (dired-test))

(tables:set! jobs:computers "away" (lambda (name job on-value on-end) (values (lambda (v age on-lost) (void)) void void)))

(test "a listing on a computer that never answers holds back none here"
  (test-runner:wait-until (lambda () (exists (lambda (b) (equal? (string-append (dired-test:home-path "src") "/") (dired:folder b))) (buffers:all)))))
