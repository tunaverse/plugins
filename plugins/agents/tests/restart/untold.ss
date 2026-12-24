#!tuna
(import (tuna) (test) (agents) (agents-test))

(agents-test:tell! (list "new" (get-process-id)) (agents-test:idle "New"))
