#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (jsonrpc) (buffers) (document) (views) (layout) (modes)
        (faces) (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define path (string-append project "/tokens.fk"))

(define legend
  '("legend" ("tokenTypes" . #("variable" "function" "keyword" "custom" "namespace"))
             ("tokenModifiers" . #("readonly" "declaration" "deprecated"))))

;; let x = f(y) / x / (blank) / call z: the tokens span three lines, a
;; start counts from the one before on its line, and from the line's
;; start after a line break.
(define first-data
  '#(0 0 3 2 0  0 4 1 0 1  0 4 1 1 0  0 2 1 0 0  1 2 1 0 0  2 0 4 3 0  0 5 1 4 4))

(define first-runs
  '(("let" (keyword)) ("x" (constant variable)) ("f" (function)) ("y" (variable)) ("x" (variable))
    ("z" (diagnostic.deprecated module))))

(define (configure! answer)
  (lsp-test/servers:configure! "tokens"
    `(capabilities ("textDocumentSync" . 2) ("semanticTokensProvider" ,legend ("range" . #t) ("full" . #t)))
    `(responses ("textDocument/semanticTokens/range" . ,answer))
    '(name . "tokens")))

(define (data d) `(("data" . ,d)))

(configure! (data first-data))

(define port (lsp-test/servers:listen! "tokens" "127.0.0.1"))

(lsp:define-server tokenizer (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list tokenizer))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! path "let x = f(y)\n  x\n\ncall z\n")

(define b (lsp-test/servers:visit! path))

(define c (begin (lsp-test/servers:wait-for "tokens" "textDocument/didOpen") (car (lsp:buffer-connections b))))

(define (count method) (length (lsp-test/servers:of-method "tokens" method)))

(define (asked-range) (lsp-test/servers:ref (lsp-test/servers:last-of "tokens" "textDocument/semanticTokens/range") "params" "range"))

(define semantic-faces
  '(keyword constant variable function diagnostic.deprecated module label))

(define (runs) (lsp-test/servers:face-runs semantic-faces))

(define (runs-become expected)
  (test-runner:wait-until (lambda () (equal? expected (runs))))
  (runs))

(define (refresh! id)
  (lsp-test/servers:send! c `(("jsonrpc" . "2.0") ("id" . ,id) ("method" . "workspace/semanticTokens/refresh"))))

(test "initialize offers semantic tokens by range and whole, in the relative format, with the types and modifiers of the faces' tables, and their refresh"
  (let ([params (lsp-test/servers:ref (lsp-test/servers:last-of "tokens" "initialize") "params" "capabilities")])
    (check-equal? '(#t #t #("relative") #f #t)
      (list (lsp-test/servers:ref params "textDocument" "semanticTokens" "requests" "range")
            (lsp-test/servers:ref params "textDocument" "semanticTokens" "requests" "full")
            (lsp-test/servers:ref params "textDocument" "semanticTokens" "formats")
            (lsp-test/servers:ref params "textDocument" "semanticTokens" "multilineTokenSupport")
            (lsp-test/servers:ref params "workspace" "semanticTokens" "refreshSupport")))
    (check-equal? (list->vector (map car (tables:entries lsp:semantic-token-types)))
      (lsp-test/servers:ref params "textDocument" "semanticTokens" "tokenTypes"))
    (check (member "namespace" (vector->list (lsp-test/servers:ref params "textDocument" "semanticTokens" "tokenTypes"))))
    (check-equal? (list->vector (map car (tables:entries lsp:semantic-token-modifiers)))
      (lsp-test/servers:ref params "textDocument" "semanticTokens" "tokenModifiers"))))

(test "tokens are asked by range for the lines the view draws once open, and drawn in their type's face inside their modifiers'; a type with no entry is drawn in none"
  (check-equal? first-runs (runs-become first-runs))
  (check-equal? '(0 0 4 0) (list (lsp-test/servers:ref (asked-range) "start" "line") (lsp-test/servers:ref (asked-range) "start" "character")
                                 (lsp-test/servers:ref (asked-range) "end" "line") (lsp-test/servers:ref (asked-range) "end" "character")))
  (check-equal? 0 (count "textDocument/semanticTokens/full")))

(define (layer-runs)
  (let* ([doc (buffers:document b)]
         [layer (find (lambda (l) (= -8 (buffers:layer-priority l))) (buffers:layers b))])
    (map (lambda (s) (list (document:text doc (car s) (cadr s)) (cdr (assq 'face (caddr s)))))
         (buffers:spans layer 0 (document:length doc)))))

(test "the colours move with an edit, and text typed at a token's end takes its face, until the next answer"
  (options:set! lsp:send-changes-delay 30)
  (buffers:replace! b 1 1 "  ")
  (buffers:replace! b 8 8 "x")
  (check-equal? '(("let" keyword) ("xx" (constant variable)) ("f" function) ("y" variable) ("x" variable)
                  ("z" (diagnostic.deprecated module)))
                (layer-runs))
  (options:set! lsp:send-changes-delay 0.05)
  (buffers:replace! b 8 9 "")
  (buffers:replace! b 1 3 "")
  (check-equal? first-runs (runs-become first-runs)))

(test "an edit sent to the server asks again, and the answer replaces the colours"
  (configure! (data '#(0 0 3 1 0)))
  (let ([asked (count "textDocument/semanticTokens/range")])
    (buffers:replace! b 5 6 "w")
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 1))
    (check-equal? '(("let" (function))) (runs-become '(("let" (function))))))
  (configure! (data first-data))
  (buffers:replace! b 5 6 "x")
  (check-equal? first-runs (runs-become first-runs)))

(test "an answer counts on the text it was asked about, though the buffer changed while the server answered"
  (options:set! lsp:send-changes-delay 30)
  (configure! `(hold "late" ,(data '#(0 4 1 1 0  3 5 1 2 0))))
  (let ([asked (count "textDocument/semanticTokens/range")])
    (refresh! "refresh-1")
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 1))
    (buffers:replace! b 1 1 "\n")
    ;; lsp:notify would send the edit first, and the server would answer
    ;; for the new text.
    (jsonrpc:notify c "fake/release" '(("key" . "late")))
    (check-equal? '(("x" (function)) ("z" (keyword))) (runs-become '(("x" (function)) ("z" (keyword)))))
    (check-equal? '(("x" function) ("z" keyword)) (layer-runs)))
  (check-equal? 'null (lsp-test/servers:ref (lsp-test/servers:answered "tokens" "refresh-1") "result"))
  (configure! (data first-data))
  (options:set! lsp:send-changes-delay 0.05)
  (buffers:replace! b 1 2 "")
  (check-equal? first-runs (runs-become first-runs)))

(test "a request for tokens that a newer one replaces before its answer is cancelled, and the newer answer is drawn"
  (configure! `(hold "tokens" ,(data '#(0 0 3 0 0))))
  (let ([asked (count "textDocument/semanticTokens/range")])
    (refresh! "refresh-2")
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 1))
    (let ([first (lsp-test/servers:ref (lsp-test/servers:last-of "tokens" "textDocument/semanticTokens/range") "id")])
      (configure! `(hold "tokens" ,(data '#(0 0 3 1 0))))
      (refresh! "refresh-3")
      (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 2))
      (test-runner:wait-until
        (lambda () (member first (map (lambda (m) (lsp-test/servers:ref m "params" "id")) (lsp-test/servers:of-method "tokens" "$/cancelRequest")))))))
  (lsp:notify c "fake/release" '(("key" . "tokens")))
  (check-equal? '(("let" (function))) (runs-become '(("let" (function)))))
  (configure! (data first-data))
  (refresh! "refresh-4")
  (check-equal? first-runs (runs-become first-runs)))

(test "a type another plugin maps to a face in lsp:semantic-token-types is drawn in it"
  (tables:set! lsp:semantic-token-types "custom" faces:label)
  (refresh! "refresh-5")
  (let ([custom (append (reverse (cdr (reverse first-runs))) '(("call" (label)) ("z" (diagnostic.deprecated module))))])
    (check-equal? custom (runs-become custom)))
  (tables:remove! lsp:semantic-token-types "custom")
  (refresh! "refresh-6")
  (check-equal? first-runs (runs-become first-runs)))

(test "tokens that cannot be read are reported once and change nothing"
  (configure! (data '#(0 0 3 2)))
  (lsp-test/servers:said!)
  (let ([asked (count "textDocument/semanticTokens/range")])
    (refresh! "refresh-7")
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 1))
    (configure! (data '#(9 0 3 2 0)))
    (refresh! "refresh-8")
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 2))
    ;; The server answers in order, so this answer comes after the
    ;; tokens'.
    (lsp:request c "fake/directory" '()))
  (check-equal? '("lsp: tokens sent semantic tokens that cannot be read: 4 numbers, not five for each token")
                (lsp-test/servers:said!))
  (check-equal? first-runs (runs))
  (configure! (data first-data)))

(test "with semantic-tokens among the buffer's ignored capabilities, the colours go at the next edit and none is asked for"
  (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities semantic-tokens)))
  (let ([asked (count "textDocument/semanticTokens/range")] [changed (count "textDocument/didChange")])
    (buffers:replace! b 5 6 "w")
    (lsp-test/servers:wait-for "tokens" "textDocument/didChange" (+ changed 1))
    (check-equal? '() (runs-become '()))
    (check-equal? asked (count "textDocument/semanticTokens/range")))
  (buffers:with-buffer b (options:unset-local! lsp:ignored-capabilities))
  (buffers:replace! b 5 6 "x")
  (check-equal? first-runs (runs-become first-runs)))

(test "the colours go when the buffer is released, and come back when it is managed again"
  (buffers:with-buffer b (modes:set-major-mode modes:fundamental b))
  (check-equal? '() (runs-become '()))
  (buffers:with-buffer b (modes:set-major-mode lsp-test/servers:fake-mode b))
  (check-equal? first-runs (runs-become first-runs)))

(define long-path (string-append project "/long.fk"))

(lsp-test/servers:write-file! long-path
  (apply string-append (map (lambda (n) (string-append "(line " (number->string n) ")\n")) (iota 2000))))

(test "a view that draws past what was asked asks again for what it draws"
  (let* ([long (lsp-test/servers:visit! long-path)]
         [asked (begin (lsp-test/servers:wait-for "tokens" "textDocument/didOpen" 3)
                       (test-runner:wait-until
                         (lambda () (equal? long-path (lsp:uri->path (lsp-test/servers:ref (lsp-test/servers:last-of "tokens" "textDocument/semanticTokens/range") "params" "textDocument" "uri")))))
                       (count "textDocument/semanticTokens/range"))])
    (check (< (lsp-test/servers:ref (asked-range) "end" "line") 1000))
    (views:set-point! (lsp-test/servers:view) (- (document:length (buffers:document long)) 2))
    (test-user:settle)
    (lsp-test/servers:wait-for "tokens" "textDocument/semanticTokens/range" (+ asked 1))
    (check (> (lsp-test/servers:ref (asked-range) "end" "line") 1900))))

(test "the colours go when the connection ends"
  (layout:switch-to-buffer b)
  (check-equal? first-runs (runs-become first-runs))
  (lsp:disconnect c)
  (check-equal? '() (runs-become '())))
