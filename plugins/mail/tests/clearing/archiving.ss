#!tuna
(import (tuna) (mail store) (mail-test two-clearing))

(mail-test/two-clearing:run! "archiving" "deleting" mail/store:archive)
