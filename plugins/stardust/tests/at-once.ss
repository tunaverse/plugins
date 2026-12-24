#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (jsonrpc) (lsp) (stardust)
        (stardust-test server))

(options:set! lsp:send-changes-delay 0.05)

(stardust-test/server:configure! '(held-initialize . #t) '(values ("(double 2)" . "4")))

(define port (stardust-test/server:listen!))

(define path (stardust-test/server:in-project "namespaces/live/demo.dust"))

(stardust-test/server:write-file! (stardust-test/server:in-project ".stardust-lsp-port") (number->string port))

(stardust-test/server:write-file! path "(def s 'é') (double 2)\n")

(define b (stardust-test/server:visit! path))

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(test "C-c M-c then C-c C-e at once evaluates once Stardust has answered, at a position counted in the unit it chose"
  (views:set-point! (layout:selected-view) (- (document:line-start (buffers:document b) 2) 1))
  (stardust-test/server:answer! 'default)
  (check-equal? '()
                (reports-of
                  (lambda ()
                    (test-user:press! "C-c M-c")
                    (stardust-test/server:wait-for "initialize" 1)
                    (test-user:press! "C-c C-e")
                    (test-user:settle))))
  (check-equal? '() (stardust-test/server:commands-sent))
  (jsonrpc:notify (stardust-test/server:stardust-connection b) "fake/release" 'null)
  (test-runner:wait-until (lambda () (pair? (stardust-test/server:commands-sent))))
  (check-equal? `(("stardust.forms.evaluate"
                   (("uri" . ,(lsp:path->uri path)) ("position" ("line" . 0) ("character" . 23)) ("form" . "last") ("comment" . #f))))
                (stardust-test/server:commands-sent))
  (stardust-test/server:wait-to-say "stardust: => 4"))
