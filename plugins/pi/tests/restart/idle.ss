#!tuna
(import (tuna) (pi-test) (pi-test reopening) (processes-test holding))

(processes-test/holding:keep! "pi-pid" (pi-test/reopening:pid-of (pi-test:started (getenv "HOME") "kept-session")))
