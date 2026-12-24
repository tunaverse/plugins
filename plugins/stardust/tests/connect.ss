#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (buffers) (files) (layout) (lsp) (dust) (stardust)
        (stardust-test server) (projects-test trees))

(options:set! lsp:send-changes-delay 0.05)

(define in-project stardust-test/server:in-project)

(define root (string-append stardust-test/server:project "/"))

(define port (stardust-test/server:listen!))

(define port-file (in-project ".stardust-lsp-port"))

(stardust-test/server:write-file! (in-project "namespaces/live/demo.dust") "(defn double [x] (* 2 x))\n")

(stardust-test/server:write-file! (in-project "namespaces/live/user.dust") "(double 2)\n")

(stardust-test/server:write-file! (in-project "notes.txt") "notes\n")

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (connection-of b) (stardust-test/server:stardust-connection b))

(define (opened) (length (stardust-test/server:of-method "textDocument/didOpen")))

(test "a buffer with no config.dust above its file cannot be connected, and nothing is asked"
  (stardust-test/server:write-file! (string-append (getenv "HOME") "/loose/a.dust") "(+ 1 2)\n")
  (stardust-test/server:visit! (string-append (getenv "HOME") "/loose/a.dust"))
  (check-equal? `((stardust:connect ,(string-append "No config.dust above " (getenv "HOME") "/loose/a.dust")))
                (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle))))
  (check-equal? '() (stardust-test/server:asked!)))

(define demo (stardust-test/server:visit! (in-project "namespaces/live/demo.dust")))

(define fallback (list (string-append "Stardust for " root " at (default 127.0.0.1:1980): ") "127.0.0.1:1980"))

(test "with no port file and no endpoint chosen, the prompt offers Stardust's own default, 127.0.0.1:1980"
  (stardust-test/server:answer! "nonsense")
  (check-equal? '((stardust:connect "Not an address: nonsense"))
                (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle))))
  (check-equal? (list fallback) (stardust-test/server:asked!)))

(test "an answer that is not a port, HOST:PORT or [HOST]:PORT is not an address"
  (for-each
    (lambda (answer)
      (stardust-test/server:answer! answer)
      (check-equal? `((stardust:connect ,(string-append "Not an address: " answer)))
                    (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle))))
      (stardust-test/server:asked!))
    '("nonsense" "host:" ":1981" "1981:host" "::1:1981" "[::1]1981" "localhost:70000" "0" "99999999999999999999" "\x661;\x669;\x668;\x661;")))

(test "a port file holding no port, or one that cannot be read, is passed over for 127.0.0.1:1980"
  (for-each
    (lambda (content)
      (stardust-test/server:write-file! port-file content)
      (stardust-test/server:answer! "nonsense")
      (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle)))
      (check-equal? (list fallback) (stardust-test/server:asked!)))
    '("99999999999999999999" "\x661;\x669;\x668;\x661;" "70000" "port"))
  (stardust-test/server:write-file! port-file (number->string port))
  (chmod port-file #o000)
  (stardust-test/server:answer! "nonsense")
  (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle)))
  (check-equal? (list fallback) (stardust-test/server:asked!))
  (delete-file port-file))

(test "a port file that is a link, even to a file holding a port, is not read"
  (stardust-test/server:write-file! (string-append (getenv "HOME") "/elsewhere") (number->string port))
  (system (format "ln -s '~a/elsewhere' '~a'" (getenv "HOME") port-file))
  (stardust-test/server:answer! "nonsense")
  (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle)))
  (check-equal? (list fallback) (stardust-test/server:asked!))
  (delete-file port-file))

(define (refused-value? c)
  (let ([m (condition-message c)] [tail "is not a valid value for stardust:port-files"])
    (and (>= (string-length m) (string-length tail))
         (string=? tail (substring m (- (string-length m) (string-length tail)) (string-length m))))))

(test "the port files are named only in the project's own folder, so no folder on the way can be a link out of it"
  (for-each (lambda (name) (check-raises refused-value? (options:set! stardust:port-files (list name))))
            '("../elsewhere" "/tmp/port" "run/port" "." ".." ""))
  (check-equal? '(".stardust-lsp-port") (stardust:port-files)))

(test "another machine's address is confirmed first; declined, nothing connects"
  (stardust-test/server:answer! "10.255.255.1:1981" #f)
  (test-user:press! "C-c M-c")
  (test-user:settle)
  (check-equal? (list fallback
                      "10.255.255.1 is another machine; the connection is not encrypted or authenticated. Connect? ")
                (stardust-test/server:asked!))
  (check-equal? '() (lsp:buffer-connections demo))
  (check-equal? 0 (stardust-test/server:connections-made)))

(test "the port file's port, read without a newline, is the prompt's default; taken, it connects the project's DUST buffers alone and says where"
  (stardust-test/server:write-file! port-file (number->string port))
  (let ([user (stardust-test/server:visit! (in-project "namespaces/live/user.dust"))]
        [notes (stardust-test/server:visit! (in-project "notes.txt"))])
    (layout:switch-to-buffer demo)
    (test-user:settle)
    (stardust-test/server:said!)
    (stardust-test/server:answer! 'default)
    (test-user:press! "C-c M-c")
    (let ([endpoint (format "127.0.0.1:~a" port)])
      (check-equal? (list (list (format "Stardust for ~a at (default ~a): " root endpoint) endpoint)) (stardust-test/server:asked!))
      (stardust-test/server:wait-to-say (format "Stardust at ~a serves ~a" endpoint root)))
    (stardust-test/server:wait-for "textDocument/didOpen" 2)
    (check (connection-of demo))
    (check (eq? (connection-of demo) (connection-of user)))
    (check-equal? root (lsp:connection-root (connection-of demo)))
    (check-equal? (format "stardust 127.0.0.1:~a" port) (lsp:connection-title (connection-of demo)))
    (check-equal? '() (lsp:buffer-connections notes))
    (check-equal? 1 (stardust-test/server:connections-made))))

(test "a DUST buffer visited later joins the live connection without a question"
  (stardust-test/server:write-file! (in-project "namespaces/live/later.dust") "(double 3)\n")
  (let ([later (stardust-test/server:visit! (in-project "namespaces/live/later.dust"))])
    (stardust-test/server:wait-for "textDocument/didOpen" 3)
    (check (eq? (connection-of demo) (connection-of later)))
    (check-equal? '() (stardust-test/server:asked!))
    (check-equal? 1 (stardust-test/server:connections-made))))

(test "lsp:ensure in DUST buffers keeps the attachment"
  (hooks:add! dust:mode-hook lsp:ensure)
  (buffers:with-buffer demo (lsp:ensure-now))
  (check (connection-of demo)))

(test "connecting again at the same endpoint asks nothing more and keeps the connection"
  (let ([c (connection-of demo)])
    (stardust-test/server:answer! 'default)
    (test-user:press! "C-c M-c")
    (test-user:settle)
    (check-equal? 1 (length (stardust-test/server:asked!)))
    (check (eq? c (connection-of demo)))
    (check-equal? 1 (stardust-test/server:connections-made))))

(test "the remembered endpoint is the default thereafter, and another one asks before the project is disconnected; declined, nothing changes"
  (let ([c (connection-of demo)] [endpoint (format "127.0.0.1:~a" port)])
    (stardust-test/server:answer! "127.0.0.1:1" #f)
    (test-user:press! "C-c M-c")
    (test-user:settle)
    (check-equal? (list (list (format "Stardust for ~a at (default ~a): " root endpoint) endpoint)
                        (format "Disconnect ~a from stardust ~a first? " root endpoint))
                  (stardust-test/server:asked!))
    (check (eq? c (connection-of demo)))))

(test "a nested project with a config.dust of its own is not attached when its parent connects, even after it was connected and disconnected"
  (let* ([nested-root (in-project "examples/x/")]
         [nested-path (string-append nested-root "namespaces/n/a.dust")])
    (stardust-test/server:write-file! (string-append nested-root "config.dust") "{}\n")
    (stardust-test/server:write-file! nested-path "(+ 1 2)\n")
    (let ([n (stardust-test/server:visit! nested-path)] [before (stardust-test/server:connections-made)])
      (check-equal? '() (lsp:buffer-connections n))
      (stardust-test/server:answer! (format "127.0.0.1:~a" port))
      (test-user:press! "C-c M-c")
      (test-user:settle)
      (check-equal? (list (list (string-append "Stardust for " nested-root " at (default 127.0.0.1:1980): ") "127.0.0.1:1980"))
                    (stardust-test/server:asked!))
      (test-runner:wait-until (lambda () (connection-of n)))
      (stardust-test/server:wait-for-connections (+ before 1))
      (check (not (eq? (connection-of n) (connection-of demo))))
      (check-equal? nested-root (lsp:connection-root (connection-of n)))
      (stardust-test/server:press-until-ended! "C-c C-q" stardust:disconnect)
      (check-equal? #f (connection-of n))
      (let ([made (stardust-test/server:connections-made)])
        (layout:switch-to-buffer demo)
        (test-user:settle)
        (stardust-test/server:answer! 'default)
        (check-equal? '() (reports-of (lambda () (test-user:press! "C-c M-c") (test-user:settle))))
        (stardust-test/server:asked!)
        (check-equal? #f (connection-of n))
        (check (connection-of demo))
        (check-equal? made (stardust-test/server:connections-made))))
    (stardust-test/server:said!)))

(test "C-c C-q disconnects, the server keeps running, and a DUST buffer visited afterwards connects nowhere"
  (stardust-test/server:said!)
  (stardust-test/server:press-until-ended! "C-c C-q" stardust:disconnect)
  (check-equal? #f (connection-of demo))
  (check-equal? (list (format "stardust disconnected from 127.0.0.1:~a" port)) (stardust-test/server:said!))
  (stardust-test/server:write-file! (in-project "namespaces/live/after.dust") "(double 4)\n")
  (let ([after (stardust-test/server:visit! (in-project "namespaces/live/after.dust"))])
    (projects-test/trees:wait-for-finding)
    (check-equal? '() (lsp:buffer-connections after)))
  (check-equal? '((stardust:disconnect "Not connected to Stardust; C-c M-c connects"))
                (reports-of (lambda () (test-user:press! "C-c C-q") (test-user:settle)))))

(test "connected again, a lost connection is not made again, and a DUST buffer visited afterwards connects nowhere"
  (define made (+ (stardust-test/server:connections-made) 1))
  (stardust-test/server:answer! 'default)
  (test-user:press! "C-c M-c")
  (test-user:settle)
  (stardust-test/server:asked!)
  (test-runner:wait-until (lambda () (connection-of demo)))
  (stardust-test/server:wait-for-connections made)
  (let ()
    (lsp:notify (connection-of demo) "exit" 'null)
    (test-runner:wait-until (lambda () (not (connection-of demo))))
    (stardust-test/server:write-file! (in-project "namespaces/live/lost.dust") "(double 5)\n")
    (let ([lost (stardust-test/server:visit! (in-project "namespaces/live/lost.dust"))])
      (projects-test/trees:wait-for-finding)
      (check-equal? '() (lsp:buffer-connections lost)))
    (check-equal? made (stardust-test/server:connections-made))))

(test "every DUST buffer of the project is served at once however slow the disk, so a connection lost then is not made again for the rest"
  (let ([made (+ (stardust-test/server:connections-made) 1)] [user (files:buffer-visiting (in-project "namespaces/live/user.dust"))])
    (layout:switch-to-buffer demo)
    (projects-test/trees:finding-slowly
      (lambda ()
        (stardust-test/server:answer! 'default)
        (test-user:press! "C-c M-c")
        (test-runner:wait-until (lambda () (connection-of demo)))
        (check (eq? (connection-of demo) (connection-of user)))
        (stardust-test/server:wait-for-connections made)
        (lsp:notify (connection-of demo) "exit" 'null)
        (test-runner:wait-until (lambda () (not (connection-of demo))))
        (projects-test/trees:wait-for-finding)))
    (check-equal? made (stardust-test/server:connections-made))))
