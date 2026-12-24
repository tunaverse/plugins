#!tuna
(import (tuna) (test) (test-runner) (runs) (buffers) (remote-test) (remote-test building))

(test "a second Tuna of the data folder is refused the build of one that runs"
  (test-runner:wait-until (lambda () (and (buffers:find "*build*") (runs:status (buffers:find "*build*")))))
  (check (remote-test/building:holds? "Run was lost from sight: on ssh:box: another Tuna has the program, or its holder does not answer")))
