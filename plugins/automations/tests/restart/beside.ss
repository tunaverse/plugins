#!tuna
(import (tuna) (test) (automations) (automations runs))

(test "the run of the other Tuna is still going"
  (automations:tick!)
  (check-equal? '(running)
    (map automations/runs:run-status (automations/runs:of (automations:automation-id (car (automations:all)))))))
