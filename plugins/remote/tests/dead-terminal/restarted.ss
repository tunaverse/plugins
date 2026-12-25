#!tuna
(import (tuna) (test) (test-runner) (buffers) (processes) (terminal) (terminal-test) (remote-test) (remote-test shells))

(test "a shell on a computer that was started again shows its last screen and why it is gone"
  (remote-test/shells:wait-until-has "[box was restarted, or is another computer now, so the shell is gone.]")
  (check (remote-test/shells:has? "\nready\n")))
