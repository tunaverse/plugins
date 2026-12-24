#!tuna
(import (tuna) (test) (test-runner) (buffers) (runs) (remote-test) (remote-test building))

(define file (string-append remote-test:box "/saved"))

(test "the build is shown while the save of the Tuna that died still writes, which ends whole"
  (test-runner:wait-until (lambda () (remote-test/building:holds? "line 6\n")))
  (check-equal? '() (remote-test:take-asked!))
  (check-equal? "first half, " (remote-test:read-text file))
  (test-runner:wait-until (lambda () (string=? "first half, second half" (remote-test:read-text file))))
  (check-equal? 3 (remote-test/building:ended))
  (check-equal? remote-test/building:output (remote-test/building:shown)))
