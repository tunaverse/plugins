#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (jsonrpc) (buffers) (document) (views) (layout) (files)
        (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define path (string-append project "/hints.fk"))

;; The shapes a real server sends: a string label after its form, padded
;; on the left, with a plain-text tooltip holding the whole value only
;; when the label is shortened.
(define (hint line character label . more)
  `(("position" ("line" . ,line) ("character" . ,character)) ("label" . ,label) ("paddingLeft" . #t) ,@more))

(define first-hints
  (vector (hint 0 3 "⇒ 14")
          (hint 2 3 "⇒ {entities …" '("tooltip" ("kind" . "plaintext") ("value" . "{entities {_n #link 81}\n tx 83}")))))

(define typed-hints
  (vector `(("position" ("line" . 0) ("character" . 1)) ("label" . ": int") ("kind" . 1))
          `(("position" ("line" . 2) ("character" . 1)) ("label" . #((("value" . "n")) (("value" . ":")))) ("kind" . 2)
            ("paddingRight" . #t) ("tooltip" . "the count"))))

(define (configure! hints)
  (lsp-test/servers:configure! "hints"
    '(capabilities ("textDocumentSync" . 2) ("inlayHintProvider" . #t))
    `(responses ("textDocument/inlayHint" . ,hints))
    '(name . "hints")))

(configure! first-hints)

(define port (lsp-test/servers:listen! "hints" "127.0.0.1"))

(lsp:define-server hinter (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list hinter))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! path "(a)\n\n(b)\n")

(define b (lsp-test/servers:visit! path))

(define c (begin (lsp-test/servers:wait-for "hints" "textDocument/didOpen") (car (lsp:buffer-connections b))))

(define (count method) (length (lsp-test/servers:of-method "hints" method)))

(define (asked-range) (lsp-test/servers:ref (lsp-test/servers:last-of "hints" "textDocument/inlayHint") "params" "range"))

(define (drawn)
  (test-user:settle)
  (map (lambda (e)
         (list (test-user:element-text e)
               (map (lambda (f) (test-user:element-attribute f "data-face")) (test-user:elements-with e "data-face"))
               (exists (lambda (f) (test-user:element-attribute f "title")) (test-user:elements-with e "data-face"))))
       (test-user:elements (test-user:screen) "lsp-inlay-hint")))

(define (drawn-becomes expected)
  (test-runner:wait-until (lambda () (equal? expected (drawn))))
  (drawn))

(define (places)
  (let ([doc (buffers:document b)])
    (list-sort (lambda (x y) (< (car x) (car y)))
      (apply append
        (map (lambda (layer)
               (filter values
                 (map (lambda (span)
                        (let ([d (cdr (or (assq 'before (caddr span)) '(#f . #f)))])
                          (and (vector? d) (= (vector-length d) 2) (list? (vector-ref d 1)) (assq 'label (vector-ref d 1))
                               (let ([line (document:line doc (car span))])
                                 (list line (- (car span) (max 1 (document:line-start doc line))) (cdr (assq 'label (vector-ref d 1))))))))
                      (buffers:spans layer 0 (document:length doc)))))
             (buffers:layers b))))))

(define first-drawn
  '((" ⇒ 14" ("shadow" "lsp.inlay-hint") #f)
    (" ⇒ {entities …" ("shadow" "lsp.inlay-hint") "{entities {_n #link 81}\n tx 83}")))

(test "initialize offers inlay hints and their refresh"
  (let ([params (lsp-test/servers:ref (lsp-test/servers:last-of "hints" "initialize") "params" "capabilities")])
    (check-equal? '(#f #t) (list (lsp-test/servers:ref params "textDocument" "inlayHint" "dynamicRegistration")
                                 (lsp-test/servers:ref params "workspace" "inlayHint" "refreshSupport")))))

(test "hints are asked for the range the view draws once open, and drawn before their positions, padded, in lsp.inlay-hint inside shadow, a tooltip as the title"
  (check-equal? first-drawn (drawn-becomes first-drawn))
  (check-equal? '(0 0 3 0) (list (lsp-test/servers:ref (asked-range) "start" "line") (lsp-test/servers:ref (asked-range) "start" "character")
                                 (lsp-test/servers:ref (asked-range) "end" "line") (lsp-test/servers:ref (asked-range) "end" "character")))
  (check-equal? '((1 3 "⇒ 14") (3 3 "⇒ {entities …")) (places)))

(test "a hint moves with an edit before it until the next answer"
  (options:set! lsp:send-changes-delay 30)
  (buffers:replace! b 1 1 "xy")
  (check-equal? '((1 5 "⇒ 14") (3 3 "⇒ {entities …")) (places))
  (options:set! lsp:send-changes-delay 0.05))

(test "an edit sent to the server asks again, and the answer replaces the hints"
  (configure! (vector (hint 2 1 "⇒ 15")))
  (let ([asked (count "textDocument/inlayHint")])
    (buffers:replace! b 1 3 "")
    (lsp-test/servers:wait-for "hints" "textDocument/inlayHint" (+ asked 1))
    (check-equal? '((" ⇒ 15" ("shadow" "lsp.inlay-hint") #f)) (drawn-becomes '((" ⇒ 15" ("shadow" "lsp.inlay-hint") #f))))
    (check-equal? '((3 1 "⇒ 15")) (places))))

(test "an answer counts on the text it was asked about, though the buffer changed while the server answered"
  (options:set! lsp:send-changes-delay 30)
  (configure! `(hold "late" ,(vector (hint 2 3 "⇒ late"))))
  (let ([asked (count "textDocument/inlayHint")])
    (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-1") ("method" . "workspace/inlayHint/refresh")))
    (lsp-test/servers:wait-for "hints" "textDocument/inlayHint" (+ asked 1))
    (buffers:replace! b 1 1 "\n")
    ;; lsp:notify would send the edit first, and the server would answer
    ;; for the new text.
    (jsonrpc:notify c "fake/release" '(("key" . "late")))
    (test-runner:wait-until (lambda () (equal? '((4 3 "⇒ late")) (places)))))
  (check-equal? 'null (lsp-test/servers:ref (lsp-test/servers:answered "hints" "refresh-1") "result"))
  (configure! first-hints)
  (options:set! lsp:send-changes-delay 0.05)
  (buffers:replace! b 1 2 "")
  (check-equal? first-drawn (drawn-becomes first-drawn)))

(test "a request for hints that a newer one replaces before its answer is cancelled, and the newer answer is drawn"
  (configure! `(hold "hints" ,(vector (hint 0 3 "⇒ old"))))
  (let ([asked (count "textDocument/inlayHint")])
    (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-3") ("method" . "workspace/inlayHint/refresh")))
    (lsp-test/servers:wait-for "hints" "textDocument/inlayHint" (+ asked 1))
    (let ([first (lsp-test/servers:ref (lsp-test/servers:last-of "hints" "textDocument/inlayHint") "id")])
      (configure! `(hold "hints" ,first-hints))
      (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-4") ("method" . "workspace/inlayHint/refresh")))
      (lsp-test/servers:wait-for "hints" "textDocument/inlayHint" (+ asked 2))
      (test-runner:wait-until
        (lambda () (member first (map (lambda (m) (lsp-test/servers:ref m "params" "id")) (lsp-test/servers:of-method "hints" "$/cancelRequest")))))))
  (lsp:notify c "fake/release" '(("key" . "hints")))
  (configure! first-hints)
  (check-equal? first-drawn (drawn-becomes first-drawn)))

(test "the server's workspace/inlayHint/refresh asks again and is answered"
  (configure! typed-hints)
  (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-2") ("method" . "workspace/inlayHint/refresh")))
  (let ([typed '((": int" ("shadow" "lsp.type-hint") #f) ("n: " ("shadow" "lsp.parameter-hint") "the count"))])
    (check-equal? typed (drawn-becomes typed)))
  (test-runner:wait-until (lambda () (lsp-test/servers:answered "hints" "refresh-2"))))

(test "with inlay-hint among the buffer's ignored capabilities, the hints go at the next edit and none is asked for"
  (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities inlay-hint)))
  (let ([asked (count "textDocument/inlayHint")] [changed (count "textDocument/didChange")])
    (buffers:replace! b 1 1 "z")
    (lsp-test/servers:wait-for "hints" "textDocument/didChange" (+ changed 1))
    (check-equal? '() (drawn-becomes '()))
    (check-equal? asked (count "textDocument/inlayHint")))
  (buffers:with-buffer b (options:unset-local! lsp:ignored-capabilities))
  (buffers:replace! b 1 2 ""))

(define long-path (string-append project "/long.fk"))

(lsp-test/servers:write-file! long-path
  (apply string-append (map (lambda (n) (string-append "(line " (number->string n) ")\n")) (iota 2000))))

(test "a view that draws past what was asked asks again for what it draws"
  (configure! first-hints)
  (let* ([long (lsp-test/servers:visit! long-path)] [asked (begin (lsp-test/servers:wait-for "hints" "textDocument/didOpen" 2)
                                                                  (test-runner:wait-until (lambda () (equal? long-path (lsp:uri->path (lsp-test/servers:ref (lsp-test/servers:last-of "hints" "textDocument/inlayHint") "params" "textDocument" "uri")))))
                                                                  (count "textDocument/inlayHint"))])
    (check (< (lsp-test/servers:ref (asked-range) "end" "line") 1000))
    (views:set-point! (lsp-test/servers:view) (- (document:length (buffers:document long)) 2))
    (test-user:settle)
    (lsp-test/servers:wait-for "hints" "textDocument/inlayHint" (+ asked 1))
    (check (> (lsp-test/servers:ref (asked-range) "end" "line") 1900))))

(test "the hints go when the connection ends"
  (layout:switch-to-buffer b)
  (check-equal? first-drawn (drawn-becomes first-drawn))
  (lsp:disconnect c)
  (check-equal? '() (drawn-becomes '())))
