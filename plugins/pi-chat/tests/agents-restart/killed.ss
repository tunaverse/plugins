(import (tuna) (pi-chat-test kept) (processes-test holding))

(pi-chat-test/kept:make-all!)
(pi-chat-test/kept:wait-until-saved! "seen")
(processes-test/holding:kill-self!)
