#!tuna
(import (tuna) (remote-test shells))
(remote-test/shells:die-after! "cd /tmp; echo rea''dy; sleep 2; echo meanwhile")
