#!tuna
(import (tuna) (test-runner) (remote-test) (remote-test building))

(remote-test/building:start!)
(test-runner:wait-until (lambda () (remote-test/building:holds? "line 5\n")))
(remote-test/building:wait-until-saved!)
(remote-test:kill-self!)
