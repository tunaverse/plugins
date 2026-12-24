#!tuna
(import (tuna) (pi-test reopening) (processes-test holding))

(pi-test/reopening:start-slowly! "kept-session")
(processes-test/holding:kill-self!)
