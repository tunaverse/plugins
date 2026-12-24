#!tuna
(import (test-pi) (pi client) (options))
(options:set! pi/client:command '("pi" "--from-init"))
