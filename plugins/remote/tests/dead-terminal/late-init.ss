#!tuna
(use-plugin terminal)
(import (timers))
;; As a configuration does while a plugin it uses is built.
(timers:sleep 2)
(import (jobs) (remote) (remote-test))
(remote-test:set-up!)
(remote-test:answer! (lambda () #t))
