#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (buffers) (document) (views) (layout) (modes)
        (languages) (treesit) (python) (lsp) (lsp-test servers) (treesit-test grammar))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define legend
  '("legend" ("tokenTypes" . #("variable" "function")) ("tokenModifiers" . #("readonly" "defaultLibrary"))))

;; Each server answers whole documents only, in its own unit.
(define (configure! name encoding d)
  (lsp-test/servers:configure! name
    `(capabilities ("textDocumentSync" . 2) ("positionEncoding" . ,encoding) ("semanticTokensProvider" ,legend ("full" . #t)))
    `(responses ("textDocument/semanticTokens/full" ("data" . ,d)))
    `(name . ,name)))

;; é is two bytes and one UTF-16 unit, 😀 four bytes and two units, so the
;; token over 😀 and the one over ab start and end at other numbers in
;; each unit. The second token runs past its line's end.
(configure! "u8" "utf-8" '#(0 2 4 1 0  0 5 99 0 0))
(configure! "u16" "utf-16" '#(0 1 2 1 0  0 3 99 0 0))
(configure! "u32" "utf-32" '#(0 1 1 1 0  0 2 99 0 0))

(lsp:define-server u8 (lsp:make-tcp-contact "127.0.0.1" (lsp-test/servers:listen! "u8" "127.0.0.1")))
(lsp:define-server u16 (lsp:make-tcp-contact "127.0.0.1" (lsp-test/servers:listen! "u16" "127.0.0.1")))
(lsp:define-server u32 (lsp:make-tcp-contact "127.0.0.1" (lsp-test/servers:listen! "u32" "127.0.0.1")))

(tables:set! lsp:language-servers "fakelang" '())

(define semantic-faces '(variable function constant function.builtin variable.definition number))

(define (runs) (lsp-test/servers:face-runs semantic-faces))

(define (runs-become expected)
  (test-runner:wait-until (lambda () (equal? expected (runs))))
  (runs))

(define (attached name server)
  (let ([path (string-append project "/" name ".fk")])
    (lsp-test/servers:write-file! path "é😀 ab\nnext\n")
    (let ([b (lsp-test/servers:visit! path)])
      (lsp:attach! b server)
      b)))

(test "a server without ranges is asked for the whole document, and a token is placed by its connection's unit and ends at its line's end"
  (for-each
    (lambda (name server)
      (attached name server)
      (check-equal? '(("😀" (function)) ("ab" (variable))) (runs-become '(("😀" (function)) ("ab" (variable)))))
      (let ([asked (lsp-test/servers:last-of name "textDocument/semanticTokens/full")])
        (check-equal? '(("textDocument")) (map (lambda (p) (list (car p))) (lsp-test/servers:ref asked "params")))
        (check-equal? '() (lsp-test/servers:of-method name "textDocument/semanticTokens/range"))))
    '("u8" "u16" "u32")
    (list u8 u16 u32)))

(define python python:python)

(treesit-test/grammar:build-python! (languages:grammar-commit python) (treesit:grammar-file python))

(lsp-test/servers:configure! "py"
  `(capabilities ("textDocumentSync" . 2) ("semanticTokensProvider" ,legend ("full" . #t)))
  '(responses ("textDocument/semanticTokens/full" ("data" . #(0 0 1 0 1  0 4 3 1 2))))
  '(name . "py"))

(lsp:define-server py (lsp:make-tcp-contact "127.0.0.1" (lsp-test/servers:listen! "py" "127.0.0.1")))

(tables:set! lsp:language-servers "python" (list py))

(hooks:add! python:mode-hook lsp:ensure)

(test "a server's colours lie inside the grammar's, which show where the server gives none"
  (lsp-test/servers:write-file! (string-append project "/shop.py") "x = len(1)\n")
  (lsp-test/servers:visit! (string-append project "/shop.py"))
  (let ([both '(("x" (constant variable variable.definition)) ("len" (function.builtin function function.builtin)) ("1" (number)))])
    (check-equal? both (runs-become both))))
