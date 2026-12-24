#!tuna
(import (tuna) (test) (jobs) (paths) (test-remote))

(jobs:define-disk-worker (first-line name input emit receive)
  (emit (cons (call-with-input-file name get-line) (receive .05))))

(define file (string-append (getenv "HOME") "/a.txt"))
(call-with-output-file file (lambda (p) (put-string p "one\ntwo\n")))

(test "a path there names this computer's file, and a job reads it by that name"
  (let ([path (test-remote:there file)])
    (check-equal? (list "/test:self:/" file) (list (paths:computer path) (paths:path->name path)))
    (check-equal? (cons "one" (eof-object)) (jobs:call first-line path #f))))

(test "no other pretend computer is there, nor a path there of a path that is"
  (check-raises error? (jobs:call first-line "/test:other:/a" #f))
  (check-raises assertion-violation? (test-remote:there "/test:self:/a")))
