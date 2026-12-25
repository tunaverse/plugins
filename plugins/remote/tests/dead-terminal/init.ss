#!tuna
(use-plugin terminal (config (options:set! terminal:save-interval 0.1)))
(import (jobs) (remote) (remote-test))
(remote-test:set-up!)
(remote-test:answer! (lambda () #t))
