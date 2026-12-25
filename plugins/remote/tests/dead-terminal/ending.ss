#!tuna
(import (tuna) (remote-test shells))
(remote-test/shells:die-after! "echo rea''dy; sleep 1; echo last words; exit 3")
