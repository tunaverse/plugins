#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (commands) (processes)
        (lsp) (ion) (ion-test server))

(options:set! lsp:send-changes-delay 0.05)

(define-values (port live) (ion-test/server:listen!))

(ion-test/server:write-file! (ion-test/server:in-project ".git/HEAD") "ref: refs/heads/main\n")

(define path (ion-test/server:in-project "demo.ion"))

(ion-test/server:write-file! path "set x 21\n")

(define elsewhere (string-append (getenv "HOME") "/loose/other.ion"))

(ion-test/server:write-file! elsewhere "set y 2\n")

(define (connection b) (test-runner:wait-until (lambda () (ion-test/server:ion-connection b))) (ion-test/server:ion-connection b))

(define (ready b) (let ([c (connection b)]) (test-runner:wait-until (lambda () (lsp:connection-capability c "codeLensProvider"))) c))

(define (contact b) (let ([c (lsp:connection-contact (ready b))]) (if (lsp:tcp-contact? c) (lsp:tcp-contact->string c) 'local)))

(define b (ion-test/server:visit! path))

(define other (ion-test/server:visit! elsewhere))

(define sibling
  (let ([path (ion-test/server:in-project "two.ion")])
    (ion-test/server:write-file! path "set z 3\n")
    (ion-test/server:visit! path)))

(define (in b thunk) (layout:switch-to-buffer b) (test-user:settle) (thunk))

(define (initialized) (map car (filter (lambda (m) (equal? (ion-test/server:ref (cdr m) "method") "initialize")) (ion-test/server:received))))

(define (methods-of n) (map (lambda (m) (ion-test/server:ref (cdr m) "method")) (filter (lambda (m) (= (car m) n)) (ion-test/server:received))))

(test "a port asked for must be a number from 1 to 65535"
  (in b (lambda ()
          (for-each (lambda (answer)
                      (ion-test/server:answer! answer)
                      (check-equal? '((ion:connect "Enter a port from 1 to 65535"))
                                    (ion-test/server:reports-of (lambda () (ion-test/server:press-until-ended! "C-c M-c" ion:connect)))))
                    '("0" "65536" "x" "80.5"))
          (check-equal? 'local (contact b))
          (check-equal? '((ion:disconnect "Not connected to ion live"))
                        (ion-test/server:reports-of (lambda () (ion-test/server:press-until-ended! "C-c C-q" ion:disconnect))))
          (check-equal? '(ion:status "Not connected to ion live; C-c M-c connects")
                        (guard (e [(error? e) (list (condition-who e) (condition-message e))]) (buffers:with-buffer b (ion:status)))))))

(test "C-c M-c serves the project's buffers from ion live on 127.0.0.1 in place of the local server; a buffer of another root stays local"
  (in b (lambda ()
          (ion-test/server:answer! (number->string port))
          (ion-test/server:press-until-ended! "C-c M-c" ion:connect)
          (test-runner:wait-for-value (format "127.0.0.1:~a" port) (lambda () (contact b)))))
  (check-equal? 'local (contact other))
  (ion-test/server:said!)
  (buffers:with-buffer b (ion:status))
  (check-equal? (list (format "ion live 127.0.0.1:~a: 1 evaluation, tier native, superseded 0, the last took 14.6 ms, builds none, timer none" port)) (ion-test/server:said!))
  (in b (lambda () (ion-test/server:press-until-ended! "C-c C-k" ion:evaluate-buffer)))
  (check-equal? (ion-test/server:connection-of "ion/status") (ion-test/server:connection-of "ion/evaluate")))

(test "C-c C-q serves the buffer from the local server again and leaves ion live running, so it can be joined again"
  (let ([tcp (ion-test/server:connection-of "ion/status")])
    (in b (lambda () (ion-test/server:press-until-ended! "C-c C-q" ion:disconnect)))
    (test-runner:wait-for-value 'local (lambda () (contact b)))
    (check (not (member "shutdown" (methods-of tcp))))
    (check (not (member "exit" (methods-of tcp)))))
  (in b (lambda ()
          (ion-test/server:answer! (number->string port))
          (ion-test/server:press-until-ended! "C-c M-c" ion:connect)
          (test-runner:wait-for-value (format "127.0.0.1:~a" port) (lambda () (contact b))))))

(test "a lost ion live is not connected to again unasked, and evaluating does not fall back to a local server"
  (let ([starts (length (initialized))])
    (processes:signal! live (processes:signal term))
    (test-runner:wait-until (lambda () (not (ion-test/server:ion-connection b))))
    (in b (lambda ()
            (check-equal? `((ion:evaluate-buffer ,(format "ion live on 127.0.0.1:~a is not connected; C-c M-c connects again, C-c C-q returns to the local server" port)))
                          (ion-test/server:reports-of (lambda () (ion-test/server:press-until-ended! "C-c C-k" ion:evaluate-buffer))))))
    (test-user:settle)
    (check-equal? starts (length (initialized)))
    (check-equal? #f (ion-test/server:ion-connection b))))

(test "after a lost ion live, C-c C-q in one buffer serves every Ion buffer of the project from the local server again"
  (check-equal? #f (ion-test/server:ion-connection sibling))
  (in b (lambda () (ion-test/server:press-until-ended! "C-c C-q" ion:disconnect)))
  (check-equal? '(local local) (map contact (list b sibling)))
  (check-equal? (connection b) (connection sibling)))
