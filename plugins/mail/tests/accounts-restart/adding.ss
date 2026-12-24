#!tuna
(import (tuna) (test) (test-runner) (mail-test kept))

(mail-test/kept:stub-mbsync!)
(mail-test/kept:add-accounts!)
(mail-test/kept:wait-until-fetched!)
