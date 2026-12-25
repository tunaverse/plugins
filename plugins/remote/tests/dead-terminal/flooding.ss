#!tuna
(import (tuna) (remote-test shells))
(remote-test/shells:die-after! "echo rea''dy; sleep 1; for i in $(seq 320); do yes 'a line of some length, so that there are not too many' | head -c 250000; echo $i > ~/written; done; echo; echo over")
