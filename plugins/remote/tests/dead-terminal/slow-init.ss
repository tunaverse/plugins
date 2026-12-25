#!tuna
(use-plugin terminal)
(use-plugin terminal-agents)
(import (jobs) (remote) (remote-test))
(remote-test:set-up!)
(remote-test:ssh-first! "sleep 3")
(remote-test:answer! (lambda () #t))
