#!tuna
(import (tuna) (test) (remote-test) (remote-test building))

(test "the next Tuna shows every line once and how the build ended"
  (check-equal? 3 (remote-test/building:ended))
  (check-equal? remote-test/building:output (remote-test/building:shown))
  (check-equal? '() (remote-test:take-asked!)))
