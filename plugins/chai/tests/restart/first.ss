#!tuna
(import (tuna) (test-user) (chai-test) (chai client) (chat) (chat conversation) (chai))

(chai-test:join!)

(define s (chai-test:started))

(chai-test:say! (chai-test:script "after all" (list (chai-test:tool "bash" "command" "sleep 2; echo from before"))))
(chai-test:waiting-for (lambda () (chai-test:contains? (chai-test:shown s) "sleep 2")))
(test-user:type! "unsent words")
