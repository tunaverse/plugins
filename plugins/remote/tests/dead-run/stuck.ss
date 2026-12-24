#!tuna
(import (tuna) (test) (test-runner) (options) (ask) (runs) (buffers) (remote-test) (remote-test building))

(test "a server of a Tuna that died, that does not answer, is asked about, and the build comes back after a yes"
  (check-equal? 3 (remote-test/building:ended))
  (check-equal? remote-test/building:output (remote-test/building:shown))
  (check-equal?
    '("On box, the remote server of a Tuna that has ended does not answer, and holds your programs. End it? A file it is writing could be cut short. ")
    (remote-test:take-asked!)))
