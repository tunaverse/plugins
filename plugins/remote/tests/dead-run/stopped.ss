#!tuna
(import (tuna) (test) (test-runner) (buffers) (remote-test) (processes-test family))

(test "a stop that its computer never heard of is given by the next Tuna, which shows no such build"
  (let ([pids (processes-test/family:wait-for-pids (string-append (getenv "HOME") "/pids"))])
    (test-runner:wait-until (lambda () (not (exists processes-test/family:running? pids))))
    (check-equal? #f (buffers:find "*build*"))))
