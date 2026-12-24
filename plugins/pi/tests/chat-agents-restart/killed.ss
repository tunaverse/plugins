#!tuna
(import (tuna) (pi-test kept) (processes-test holding))

(pi-test/kept:make-all!)
(pi-test/kept:wait-until-saved! "seen")
(processes-test/holding:kill-self!)
