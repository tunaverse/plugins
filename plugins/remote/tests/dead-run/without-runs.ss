#!tuna
(import (tuna) (timers) (files) (remote-test))

(files:visit (string-append "/ssh:box:" remote-test:box "/a.txt"))
(timers:sleep 3)
