#!tuna
(import (runs) (jobs) (remote) (remote-test))
(remote-test:set-up!)
(remote-test:answer! (lambda () #t))
