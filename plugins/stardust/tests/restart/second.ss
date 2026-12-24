#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (document) (layout) (modes) (runs) (lsp) (stardust)
        (stardust-test server))

(define root (string-append stardust-test/server:project "/"))

(define (contains? s part)
  (let loop ([i 0])
    (and (<= (+ i (string-length part)) (string-length s))
         (or (string=? part (substring s i (+ i (string-length part)))) (loop (+ i 1))))))

(test "after a restart the log is made again in stardust:server-mode, the same server runs, and the project's DUST buffers are served from the port its kept output names"
  (let ([b (stardust-test/server:visit! (stardust-test/server:in-project "namespaces/live/demo.dust"))])
    (test-runner:wait-until (lambda () (stardust-test/server:stardust-connection b)))
    (let ([log (buffers:find "*stardust run: ~/proj/*")]
          [port (lsp:tcp-contact-port (lsp:connection-contact (stardust-test/server:stardust-connection b)))])
      (check-equal? stardust:server-mode (modes:major-mode log))
      (check-equal? #f (runs:status log))
      (check-equal? (call-with-input-file "server-pid" read) (stardust-test/server:run-pid root))
      (check-equal? 1 (length (stardust-test/server:run-starts root)))
      (check (contains? (document:text (buffers:document log)) (format "plugin lsp listens on 127.0.0.1:~a " port)))
      (stardust-test/server:wait-to-say (format "Stardust at 127.0.0.1:~a serves ~a" port root))
      (layout:switch-to-buffer b)
      (test-user:settle)
      (stardust-test/server:press-until-ended! "C-u C-c C-q" stardust:disconnect)
      (test-runner:wait-until (lambda () (runs:status log)))
      (check-equal? 0 (runs:status log))
      (check-equal? '(term) (stardust-test/server:run-signals root)))))
