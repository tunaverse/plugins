#!tuna
(import (tuna) (mail store) (mail-test two-clearing))

(mail-test/two-clearing:run! "deleting" "archiving" mail/store:delete)
