#!tuna
(import (tuna) (test) (remote-test) (remote-test building))

(test "a computer started again says so, not that the build ended"
  (check (condition? (remote-test/building:ended)))
  (check (remote-test/building:holds? "on ssh:box: it was restarted, or is another computer now, so the program is gone")))
