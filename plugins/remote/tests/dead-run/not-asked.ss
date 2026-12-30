#!tuna
(import (tuna) (test) (test-runner) (buffers) (files) (remote-test))

(test "the next Tuna shows no such build"
  (files:visit (string-append "/ssh:box:" remote-test:box "/a.txt"))
  (check-equal? #f (buffers:find "*build*")))
