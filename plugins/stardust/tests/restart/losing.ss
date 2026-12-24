#!tuna
(import (tuna) (test-runner) (test-user) (stardust) (stardust-test server))

(define root (string-append stardust-test/server:project "/"))

(stardust-test/server:configure-run! root '(flood 1 . 20000))

(define b (begin (stardust-test/server:write-file! (stardust-test/server:in-project "namespaces/live/demo.dust") "(+ 1 2)\n")
                 (stardust-test/server:visit! (stardust-test/server:in-project "namespaces/live/demo.dust"))))

(test-user:press! "C-c M-j")
(test-runner:wait-until (lambda () (stardust-test/server:stardust-connection b)))
(call-with-output-file "server-pid" (lambda (p) (write (stardust-test/server:run-pid root) p)))
