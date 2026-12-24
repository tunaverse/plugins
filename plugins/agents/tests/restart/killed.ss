#!tuna
(import (tuna) (processes) (agents) (agents-test) (agents-test kept))

(agents-test/kept:tell-all!)
(agents-test/kept:tell-untold!)
(agents-test:tell! "gone" (agents-test:working "Gone"))
(agents:gone! agents-test:source "gone" (agents-test:failed "exited with code 137"))
(agents:set-aside (agents-test:agent "aside"))
(agents:set-aside (agents-test:agent "below"))
(agents:mark-seen! (agents-test:agent "seen"))
(agents:rename (agents-test:agent "working") "Mine")
(agents-test/kept:wait-until-saved! "Mine")
(processes:run "kill" (list "-KILL" (number->string (get-process-id))))
