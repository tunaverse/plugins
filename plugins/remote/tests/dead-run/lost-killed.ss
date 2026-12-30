#!tuna
(import (tuna) (buffers) (remote-test building))

(remote-test/building:start!)
(remote-test/building:lose!)
(buffers:kill! (buffers:find "*build*"))
