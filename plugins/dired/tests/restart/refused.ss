#!tuna
(import (tuna) (test) (test-runner) (test-remote) (tables) (jobs) (buffers) (dired) (dired-test))

(define reach (tables:ref jobs:computers "test"))
(define refused? #f)

(tables:set! jobs:computers "test"
  (lambda (name job on-value on-end)
    (spawn-task (lambda (restore) (on-end (make-message-condition "refused")) (set! refused? #t)))
    (values (lambda (v age on-lost) (void)) void void)))

(test "a listing refused at the start is opened by hand once its computer is reached, and killed"
  (test-runner:reports-during
    (lambda ()
      (test-runner:wait-until (lambda () refused?))
      (test-runner:wait-for-batch)))
  (tables:set! jobs:computers "test" reach)
  (buffers:kill! (dired:visit (test-remote:there (dired-test:home-path "src")))))
