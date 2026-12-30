#!tuna
(import (tuna) (test) (remote-test building))

(test "a build whose holder does not answer says that it was lost from sight, and what comes next"
  (remote-test/building:start!)
  (remote-test/building:lose!)
  (check (remote-test/building:holds? "or its holder does not answer\nThe next start of Tuna asks again.\n")))
