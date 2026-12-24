#!tuna
(import (hooks) (test-pi))
(hooks:add! test-pi:fake-started (lambda (f) (test-pi:hold! f "get_state")))
(import (pi client))
