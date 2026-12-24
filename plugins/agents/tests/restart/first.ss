#!tuna
(import (tuna) (test) (agents) (agents-test) (agents-test kept))

(agents-test/kept:tell-all!)
(agents-test:tell! "gone" (agents-test:working "Gone"))
(agents:gone! agents-test:source "gone" (agents-test:failed "exited with code 137"))
(agents:set-aside (agents-test:agent "aside"))
(agents:set-aside (agents-test:agent "below"))
(agents:mark-seen! (agents-test:agent "seen"))
(agents:rename (agents-test:agent "working") "Mine")

(test "every state there is, before the restart"
  (check-equal? agents-test/kept:expected (agents-test/kept:states)))

(agents-test/kept:tell-untold!)
