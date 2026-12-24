#!tuna
(import (tuna) (test) (test-runner) (options) (tables) (processes) (ask) (downloads) (acp client) (acp-test) (acp-test fake)
        (downloads-test server))

(define home (getenv "HOME"))

(define (run! program . arguments)
  (let-values ([(status output errors) (processes:run program arguments)])
    (unless (eqv? status 0) (errorf 'run! "~a ~s: ~a" program arguments (utf8->string output)))
    (utf8->string output)))

(define (write-file! path text)
  (unless (file-directory? (path-parent path)) (mkdir (path-parent path)))
  (call-with-output-file path (lambda (p) (put-string p text)) 'replace))

(define fake (acp-test/fake:command))
(define packed (string-append home "/packed"))
(define program-text (format "#!/bin/sh\nexec '~a' '~a' '~a' \"$@\"\n" (car fake) (cadr fake) (caddr fake)))
(write-file! (string-append packed "/fake-acp") program-text)
(chmod (string-append packed "/fake-acp") #o755)
(define archive (string-append home "/fake-acp.tar.gz"))
(run! "tar" "-czf" archive "-C" packed "fake-acp")

(define server (start-file-server home))
(on-exit (lambda () (file-server-stop! server)))

(define (fake-adapter version)
  (downloads:artifact "the fake adapter" version [program "fake-acp"]
    [any (downloads:archive (file-server-url server "files" "fake-acp.tar.gz") (substring (run! "sha256sum" archive) 0 64)
           (call-with-port (open-file-input-port archive) port-length) (string-length program-text) "fake-acp")]))

(tables:set! downloads:artifacts 'test:fake-adapter (fake-adapter "1"))

(define downloaded (string-append home "/.cache/tuna/downloads/test:fake-adapter/1/fake-acp"))

(tables:set! acp/client:agents 'fake
  (acp/client:agent "Fake" (cons "fake-acp" (cdddr fake)) [download 'test:fake-adapter]))

(define asked '())
(define told '())
(define answer #f)
(define waiting '())

(options:set! ask:y-or-n-reader
  (lambda (q)
    (set! asked (append asked (list q)))
    (if (eq? answer 'wait)
        (suspend (lambda (resume) (set! waiting (cons resume waiting))))
        answer)))
(options:set! ask:message-writer (lambda (text) (set! told (append told (list text)))))

(define (take-told!) (let ([t told]) (set! told '()) t))

(define (exited s) (test-runner:wait-until (lambda () (eq? (acp/client:session-activity s) 'exited))))

(test "acp/client:claude runs claude-agent-acp, from the PATH or else from the artifact acp/client:claude-adapter, Claude's adapter and Claude Code"
  (check-equal? '("claude-agent-acp") (acp/client:agent-command 'acp/client:claude))
  (check-equal? 'acp/client:claude-adapter acp/client:claude-adapter)
  (check-equal? '("Claude's ACP adapter and Claude Code" "0.114.0" "claude-agent-acp")
    (list (downloads:artifact-title acp/client:claude-adapter) (downloads:artifact-version acp/client:claude-adapter)
          (downloads:artifact-program acp/client:claude-adapter))))

(test "acp/client:agent raises when the command's program is not the artifact's program"
  (check-raises (test-runner:raised-with 'acp/client:agent "the command's program is not the artifact's program")
    (acp/client:agent "Fake" '("other-program") [download 'test:fake-adapter])))

(test "an adapter not downloaded is asked about while its sessions stay starting; a refusal ends them with its sentence"
  (set! answer 'wait)
  (let ([s (acp/client:start 'fake home)])
    (test-runner:wait-until (lambda () (pair? waiting)))
    (check-equal? 'starting (acp/client:session-activity s))
    (check-equal? '(refused "Fake is running") (acp-test:outcome (acp-test:in-task (lambda () (acp/client:restart! s)))))
    (let ([resume (car waiting)]) (set! waiting '()) (resume (lambda () #f)))
    (exited s)
    (check-equal? '((notice error "Fake could not start: the fake adapter was not downloaded")) (acp-test:transcript s))
    (check-equal? 1 (length asked))
    (check-equal? '() (acp-test/fake:started))))

(test "a link whose sessions all closed while its adapter downloaded starts no program"
  (tables:set! downloads:artifacts 'test:other-adapter (fake-adapter "2"))
  (tables:set! acp/client:agents 'other (acp/client:agent "Other" (cons "fake-acp" (cdddr fake)) [download 'test:other-adapter]))
  (set! answer 'wait)
  (let ([s (acp/client:start 'other home)])
    (test-runner:wait-until (lambda () (pair? waiting)))
    (acp/client:close! s)
    (let ([resume (car waiting)]) (set! waiting '()) (resume (lambda () #t)))
    (test-runner:wait-until (lambda () (member "Downloaded the fake adapter 2" told)))
    (test-runner:wait-for-batch)
    (check-equal? '() (filter (lambda (p) (equal? "fake-acp" (path-last (car (processes:command-line p))))) (processes:all)))
    (take-told!)))

(test "a yes downloads the adapter, and the sessions start from the program downloaded, with the command's arguments"
  (set! answer #t)
  (let ([s (acp/client:start 'fake home)])
    (acp-test:idle s)
    (check-equal? '("Downloading the fake adapter 1…" "Downloaded the fake adapter 1") (take-told!))
    (check-equal? 1 (length (acp-test/fake:started)))
    (check-equal? '("fake-acp") (list (car (acp/client:agent-command 'fake))))
    (acp/client:send! s "(exit 1 \"last line\\n\")")
    (exited s)
    (check-equal? (list 'notice 'error (format "Fake exited with status 1. It ran ~a.\nlast line" downloaded))
      (car (reverse (acp-test:transcript s))))))

(test "the adapter on the PATH wins: nothing is asked or downloaded, and the exit notice names no other program"
  (set! asked '())
  (let ([before (getenv "PATH")])
    (putenv "PATH" (string-append packed ":" before))
    (let ([s (acp/client:start 'fake home)])
      (acp-test:idle s)
      (acp/client:send! s "(exit 1 \"\")")
      (exited s)
      (check-equal? '(notice error "Fake exited with status 1.") (car (reverse (acp-test:transcript s)))))
    (putenv "PATH" before))
  (check-equal? '(() ()) (list asked (take-told!))))
