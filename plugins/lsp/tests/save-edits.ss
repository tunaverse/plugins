#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (tables) (buffers) (files) (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(define (configure! name)
  (lsp-test/servers:configure! name
    '(capabilities ("textDocumentSync" ("openClose" . #t) ("change" . 2) ("willSaveWaitUntil" . #t) ("save" ("includeText" . #f))))
    '(responses ("textDocument/willSaveWaitUntil" . #((("range" ("start" ("line" . 0) ("character" . 0)) ("end" ("line" . 0) ("character" . 0))) ("newText" . "# ")))))))

(for-each configure! '("takes" "leaves"))

(lsp:define-server takes (lsp-test/servers:fake-command "takes"))

(lsp:define-server leaves (lsp-test/servers:fake-command "leaves") (ignored-capabilities (lsp:capabilities save-edits)))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define (path name) (string-append lsp-test/servers:project "/" name ".fk"))

(define (open! name server record)
  (tables:set! lsp:language-servers "fakelang" (list server))
  (lsp-test/servers:write-file! (path name) "one\n")
  (let ([b (lsp-test/servers:visit! (path name))])
    (lsp-test/servers:wait-for record "textDocument/didOpen")
    b))

(define (save-edited! b server count)
  (buffers:replace! b 1 1 "x")
  (files:save-buffer b)
  (lsp-test/servers:wait-for server "textDocument/didSave" count))

(define (asked server) (length (lsp-test/servers:of-method server "textDocument/willSaveWaitUntil")))

(define a (open! "a" takes "takes"))

(define b (open! "b" leaves "leaves"))

(test "a save applies the edits of willSaveWaitUntil, unless lsp:ignored-capabilities holds save-edits in the buffer"
  (save-edited! a "takes" 1)
  (check-equal? '("# xone\n" 1) (list (lsp-test/servers:text a) (asked "takes")))
  (buffers:with-buffer a (options:set-local! lsp:ignored-capabilities (lsp:capabilities save-edits)))
  (save-edited! a "takes" 2)
  (check-equal? '("x# xone\n" 1) (list (lsp-test/servers:text a) (asked "takes")))
  (buffers:with-buffer a (options:unset-local! lsp:ignored-capabilities)))

(test "a server that ignores save-edits is not asked for them, though the save and didSave go on"
  (save-edited! b "leaves" 1)
  (check-equal? '("xone\n" 0) (list (lsp-test/servers:text b) (asked "leaves"))))
