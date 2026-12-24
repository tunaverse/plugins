#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (layout) (runs) (lsp) (stardust)
        (stardust-test server) (projects-test trees))

(define root (string-append stardust-test/server:project "/"))

(test "a server whose port line was dropped while Tuna was away is said to run with its port unknown, and nothing connects to it"
  (stardust-test/server:wait-to-say "Stardust for ~/proj/ runs, but its port is not known; C-c M-c connects to it")
  (let ([log (buffers:find "*stardust run: ~/proj/*")]
        [b (stardust-test/server:visit! (stardust-test/server:in-project "namespaces/live/demo.dust"))])
    (layout:switch-to-buffer b)
    (projects-test/trees:wait-for-finding)
    (check-equal? '() (lsp:buffer-connections b))
    (check-equal? '("Stardust running, port unknown")
                  (map test-user:element-text
                       (filter (lambda (e) (equal? "stardust:server-status" (test-user:element-attribute e "data-segment")))
                               (test-user:elements (test-user:screen) "status-line-segment"))))
    (stardust-test/server:said!)
    (stardust-test/server:press-until-ended! "C-c M-j" stardust:jack-in)
    (check-equal? '("Stardust for ~/proj/ runs, but its port is not known; C-c M-c connects to it") (stardust-test/server:said!))
    (layout:switch-to-buffer log)
    (test-user:settle)
    (stardust-test/server:press-until-ended! "C-c C-k" stardust:stop-server)
    (check-equal? 0 (runs:status log))
    (check-equal? '(term) (stardust-test/server:run-signals root))))
