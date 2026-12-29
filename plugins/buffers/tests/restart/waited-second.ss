#!tuna
(import (tuna) (test) (test-runner) (buffers) (buffers-test))

(buffers:promise! "promised")
(buffers-test:make-all! '("made"))

(test "before the first idle a promised name is saved in its place, and another unmade one after the buffers made"
  (test-runner:wait-for-value '("promised" "made" "gone") buffers-test:saved-order))
