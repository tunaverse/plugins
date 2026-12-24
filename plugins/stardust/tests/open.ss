#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (buffers) (lsp) (dust) (stardust)
        (stardust-test server))

(define port (stardust-test/server:listen!))

(stardust-test/server:write-file! (stardust-test/server:in-project ".stardust-lsp-port") (number->string port))

(stardust-test/server:write-file! (stardust-test/server:in-project "namespaces/live/demo.dust") "(defn double [x] (* 2 x))\n")

(hooks:add! dust:mode-hook lsp:ensure)

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(test "a fresh Tuna, as after a restart, opens and shows a DUST file without connecting, though a Stardust listens at the port its project names"
  (let ([b (stardust-test/server:visit! (stardust-test/server:in-project "namespaces/live/demo.dust"))])
    (test-user:settle)
    (check-equal? '() (lsp:buffer-connections b))
    (check-equal? 0 (stardust-test/server:connections-made))
    (check-equal? '((stardust:evaluate-last-form "Not connected to Stardust; C-c M-c connects"))
                  (reports-of (lambda () (test-user:press! "C-c C-e") (test-user:settle))))
    (check-equal? 0 (stardust-test/server:connections-made))))
