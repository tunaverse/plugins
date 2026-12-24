#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (layout) (files) (runs) (lsp) (stardust)
        (stardust-test server))

(options:set! lsp:send-changes-delay 0.05)

(define folder (string-append (getenv "HOME") "/loose/"))

(define path (string-append folder "a.dust"))

(stardust-test/server:write-file! path "(+ 1 2)\n")

(define b (stardust-test/server:visit! path))

(define (reports-of thunk)
  (map (lambda (c) (list (and (who-condition? c) (condition-who c)) (condition-message c))) (test-runner:reports-during thunk)))

(define (untouched?) (equal? '("a.dust") (directory-list folder)))

(define question
  (string-append "No config.dust above " path "; stardust run may write config.dust, namespaces/, sdks/, .agents/ and stardust.db in ~/loose/. Start it? "))

(test "with stardust:jack-in-without-config refuse, jack-in in a folder with no config.dust raises, starts nothing and writes nothing"
  (options:set! stardust:jack-in-without-config 'refuse)
  (check-equal? `((stardust:jack-in ,(string-append "No config.dust above " path ", and stardust:jack-in-without-config refuses")))
                (reports-of (lambda () (test-user:press! "C-c M-j") (test-user:settle))))
  (check-equal? '() (stardust-test/server:asked!))
  (check (untouched?)))

(test "by default it asks, naming what stardust run may write; no starts nothing, with or without C-u"
  (options:set! stardust:jack-in-without-config 'ask)
  (stardust-test/server:answer! #f #f)
  (stardust-test/server:press-until-ended! "C-c M-j" stardust:jack-in)
  (stardust-test/server:press-until-ended! "C-u C-c M-j" stardust:jack-in)
  (check-equal? (list question question) (stardust-test/server:asked!))
  (check (untouched?)))

(test "a temporary database needs a project"
  (check-raises (test-runner:raised-with 'stardust:jack-in-temporary (string-append "No config.dust above " path "; a temporary database needs a project"))
                (stardust:jack-in-temporary b))
  (check (untouched?)))

(test "answered yes, stardust run starts in the file's folder, which it makes a project, and the buffer is served"
  (stardust-test/server:answer! #t)
  (test-user:press! "C-c M-j")
  (test-runner:wait-until (lambda () (stardust-test/server:stardust-connection b)))
  (check-equal? (list question) (stardust-test/server:asked!))
  (check-equal? folder (lsp:connection-root (stardust-test/server:stardust-connection b)))
  (check (file-exists? (string-append folder "config.dust")))
  (check-equal? '(("run")) (map caddr (stardust-test/server:run-starts folder)))
  (stardust-test/server:press-until-ended! "C-u C-c C-q" stardust:disconnect)
  (buffers:kill! (buffers:find "*stardust run: ~/loose/*"))
  (delete-file (string-append folder "config.dust"))
  (delete-file (string-append folder ".fake-run")))

(test "with start, it starts without asking"
  (options:set! stardust:jack-in-without-config 'start)
  (test-user:press! "C-c M-j")
  (test-runner:wait-until (lambda () (stardust-test/server:stardust-connection b)))
  (check-equal? '() (stardust-test/server:asked!))
  (stardust-test/server:press-until-ended! "C-u C-c C-q" stardust:disconnect))

(test "the option takes ask, refuse or start only"
  (check-raises (lambda (c) #t) (options:set! stardust:jack-in-without-config 'warn))
  (check-equal? 'ask (options:default stardust:jack-in-without-config)))
