#!tuna
(import (modes) (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (keys) (commands) (buffers) (document) (views) (layout) (files)
        (lsp) (lsp-test servers) (minibuffer-test screen))

(options:set! lsp:send-changes-delay 0.05)

(define project lsp-test/servers:project)

(define path (string-append project "/lens.fk"))

;; The shapes a real server sends: an Evaluate lens on each top-level
;; form carrying the position it was computed for, and a count drawn as
;; a lens whose command has an empty name.
(define (lens line title command)
  `(("range" ("start" ("line" . ,line) ("character" . 0)) ("end" ("line" . ,line) ("character" . 3)))
    ("command" ("title" . ,title) ("command" . ,command)
               ("arguments" . #((("uri" . ,(lsp:path->uri path)) ("position" ("line" . ,line) ("character" . 0))))))))

(define unresolved `(("range" ("start" ("line" . 1) ("character" . 0)) ("end" ("line" . 1) ("character" . 0))) ("data" . 7)))

(define (resolved-titled title)
  `(("range" ("start" ("line" . 1) ("character" . 0)) ("end" ("line" . 1) ("character" . 0)))
    ("command" ("title" . ,title) ("command" . "fake.run"))))

(define resolved (resolved-titled "Run"))

(define first-lenses
  (vector (lens 0 "Evaluate" "fake.evaluate") (lens 0 "Subscribe" "fake.subscribe") unresolved (lens 2 "Evaluate" "fake.evaluate")
          (lens 3 "reactor · 0 runs" "")
          `(("range" ("start" ("line" . 3) ("character" . 5)) ("end" ("line" . 3) ("character" . 5))) ("command" ("title" . "3 references")))))

(define (configure! lenses resolve)
  (lsp-test/servers:configure! "lens"
    '(capabilities ("textDocumentSync" . 2) ("codeLensProvider" ("resolveProvider" . #t)))
    `(responses ("textDocument/codeLens" . ,lenses) ("codeLens/resolve" . ,resolve) ("workspace/executeCommand" . (("ran" . #t))))
    '(name . "lens")))

(configure! first-lenses resolved)

(define port (lsp-test/servers:listen! "lens" "127.0.0.1"))

(lsp:define-server lenser (lsp:make-tcp-contact "127.0.0.1" port))

(tables:set! lsp:language-servers "fakelang" (list lenser))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! path "(a)\n\n(b)\n(c) d\n")

(define b (lsp-test/servers:visit! path))

(define c (begin (lsp-test/servers:wait-for "lens" "textDocument/didOpen") (car (lsp:buffer-connections b))))

(define (reports-of thunk)
  (map (lambda (c) (list (condition-who c) (condition-message c))) (test-runner:reports-during thunk 1)))

(define (count method) (length (lsp-test/servers:of-method "lens" method)))

(define (rows)
  (test-user:settle)
  (map (lambda (row)
         (map (lambda (e)
                (let ([class (test-user:element-attribute e "class")])
                  (list (if (string=? class "ui-button") 'button 'label) (test-user:element-text e))))
              (filter (lambda (e) (member (test-user:element-attribute e "class") '("ui-button" "ui-label")))
                      (test-user:elements-with row "class"))))
       (test-user:elements (test-user:screen) "ui-button-row")))

(define (rows-become expected)
  (test-runner:wait-until (lambda () (equal? expected (rows))))
  (rows))

(define drawn
  '(((button "Evaluate") (button "Subscribe")) ((button "Run")) ((button "Evaluate")) ((label "reactor · 0 runs") (label "3 references"))))

(define (buttons) (test-user:elements (test-user:screen) "ui-button"))

(define (button-titled title)
  (test-user:settle)
  (find (lambda (e) (string=? title (test-user:element-text e))) (buttons)))

(define (last-command) (lsp-test/servers:ref (lsp-test/servers:last-of "lens" "workspace/executeCommand") "params"))

(keys:bind! keys:global "C-c l" lsp:code-lens)

(test "initialize offers code lenses and their refresh"
  (let ([params (lsp-test/servers:ref (lsp-test/servers:last-of "lens" "initialize") "params" "capabilities")])
    (check-equal? '(#f #t) (list (lsp-test/servers:ref params "textDocument" "codeLens" "dynamicRegistration")
                                 (lsp-test/servers:ref params "workspace" "codeLens" "refreshSupport")))))

(test "lenses are asked for once open and drawn as a row of buttons above each line, in order of their start; a lens whose command has an empty name or none is a label, and one with no command is drawn once resolved"
  (check-equal? drawn (rows-become drawn))
  (check-equal? 1 (length (lsp-test/servers:of-method "lens" "codeLens/resolve")))
  (check-equal? 7 (lsp-test/servers:ref (lsp-test/servers:last-of "lens" "codeLens/resolve") "params" "data")))

(test "a click on a lens runs its command through workspace/executeCommand and asks for the lenses again"
  (let ([asked (count "textDocument/codeLens")])
    (test-user:click-element! (button-titled "Subscribe"))
    (lsp-test/servers:wait-for "lens" "workspace/executeCommand")
    (check-equal? (list "fake.subscribe" 0) (list (lsp-test/servers:ref (last-command) "command")
                                                  (lsp-test/servers:ref (last-command) "arguments" 0 "position" "line")))
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))))

(define commands-ended '())

(hooks:add! commands:after-command (lambda (command) (set! commands-ended (cons command commands-ended))))

(test "a click on a label runs nothing: lsp:code-lens does not run, and nothing is sent or reported"
  (let ([ran (count "workspace/executeCommand")])
    (set! commands-ended '())
    (check-equal? '() (test-runner:reports-during
                        (lambda ()
                          (test-user:click-element! (car (test-user:elements (test-user:screen) "ui-label")))
                          (test-user:settle))))
    (check (pair? commands-ended))
    (check (not (memq lsp:code-lens commands-ended)))
    (check-equal? ran (count "workspace/executeCommand"))))

(test "an edit sent to the server asks for the lenses again, and the new answer is drawn"
  (configure! (vector (lens 0 "Evaluate" "fake.evaluate") (lens 3 "Evaluate" "fake.evaluate")) resolved)
  (let ([asked (count "textDocument/codeLens")])
    (buffers:replace! b 1 1 "x")
    (lsp-test/servers:wait-for "lens" "textDocument/didChange")
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))
    (check-equal? '(((button "Evaluate")) ((button "Evaluate"))) (rows-become '(((button "Evaluate")) ((button "Evaluate")))))))

(test "the server's workspace/codeLens/refresh asks for every lens again and is answered"
  (configure! first-lenses resolved)
  (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-1") ("method" . "workspace/codeLens/refresh")))
  (check-equal? drawn (rows-become drawn))
  (test-runner:wait-until (lambda () (lsp-test/servers:answered "lens" "refresh-1")))
  (check-equal? 'null (lsp-test/servers:ref (lsp-test/servers:answered "lens" "refresh-1") "result")))

(define (mark-of e) (test-user:element-attribute e "data-tuna-at"))

;; A page shows a row until the screen that replaces it arrives, so a
;; click may carry the mark of an answer the server has since replaced;
;; the newest screen's button is given the mark it had then.
(define (marked-as-before! e mark)
  (set-car! (cdr (assq 'data-tuna-at (cdr (assq '\x40; (cdr e))))) mark))

(test "a click on a lens of an answer the server has since replaced runs nothing and says the lens changed"
  (let ([old (mark-of (button-titled "Subscribe"))] [ran (count "workspace/executeCommand")] [asked (count "textDocument/codeLens")])
    (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-2") ("method" . "workspace/codeLens/refresh")))
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))
    (test-runner:wait-until (lambda () (not (equal? old (mark-of (button-titled "Subscribe"))))))
    (let ([now (button-titled "Subscribe")])
      (marked-as-before! now old)
      (check-equal? '((lsp:code-lens "Stale click: the code lens changed"))
                    (reports-of (lambda () (test-user:click-element! now) (test-user:settle)))))
    (check-equal? ran (count "workspace/executeCommand"))))

(test "a click on a lens after an edit moved the lines, before the server answers again, runs nothing and says the lens changed"
  (options:set! lsp:send-changes-delay 30)
  (let ([ran (count "workspace/executeCommand")])
    (buffers:replace! b 1 1 "\n")
    (test-user:settle)
    (check-equal? '((lsp:code-lens "Stale click: the code lens changed"))
                  (reports-of (lambda () (test-user:click-element! (button-titled "Subscribe")) (test-user:settle))))
    (check-equal? ran (count "workspace/executeCommand")))
  (options:set! lsp:send-changes-delay 0.05)
  (buffers:replace! b 1 2 "")
  (rows-become drawn))

(define (go-to-line! line)
  (let ([doc (buffers:document b)])
    (views:set-point! (lsp-test/servers:view) (document:line-start doc line))))

(test "lsp:code-lens from a key asks for the lenses of point's line: one runs at once"
  (check (modes:command-for-view? lsp:code-lens (lsp-test/servers:view)))
  (go-to-line! 3)
  (let ([ran (count "workspace/executeCommand")])
    (lsp-test/servers:press-until-ended! "C-c l" lsp:code-lens)
    (lsp-test/servers:wait-for "lens" "workspace/executeCommand" (+ ran 1))
    (check-equal? (list "fake.evaluate" 2) (list (lsp-test/servers:ref (last-command) "command")
                                                 (lsp-test/servers:ref (last-command) "arguments" 0 "position" "line")))))

(test "two lenses on point's line are asked between"
  (go-to-line! 1)
  (let ([ran (count "workspace/executeCommand")])
    (lsp-test/servers:press-until-prompt! "C-c l")
    (check-equal? "Code lens: " (minibuffer-test/screen:question))
    (test-user:type! "Subscribe")
    (test-user:press! "RET")
    (lsp-test/servers:wait-for "lens" "workspace/executeCommand" (+ ran 1))
    (check-equal? "fake.subscribe" (lsp-test/servers:ref (last-command) "command"))))

(test "a line whose lenses are only labels, or a line with none, has no code lens to run, and an empty command name is never sent"
  (let ([ran (count "workspace/executeCommand")])
    (for-each
      (lambda (line)
        (go-to-line! line)
        (check-equal? '((lsp:code-lens "No code lens here"))
                      (reports-of (lambda () (lsp-test/servers:press-until-ended! "C-c l" lsp:code-lens) (test-user:settle)))))
      '(4 5))
    (check-equal? ran (count "workspace/executeCommand"))
    (check (not (exists (lambda (m) (equal? "" (lsp-test/servers:ref m "params" "command")))
                        (lsp-test/servers:of-method "lens" "workspace/executeCommand"))))))

;; Only the lenses in view are resolved, and the keys' tests left point,
;; and so the view, at the end.
(define (view-top!)
  (views:set-point! (lsp-test/servers:view) 1)
  (test-user:settle))

(test "a lens being resolved is drawn as an ellipsis until the server answers"
  (view-top!)
  (configure! first-lenses `(hold "resolve" ,resolved))
  (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-3") ("method" . "workspace/codeLens/refresh")))
  (let ([waiting '(((button "Evaluate") (button "Subscribe")) ((label "…")) ((button "Evaluate"))
                   ((label "reactor · 0 runs") (label "3 references")))])
    (check-equal? waiting (rows-become waiting)))
  (configure! first-lenses resolved)
  (lsp:notify c "fake/release" '(("key" . "resolve")))
  (check-equal? drawn (rows-become drawn)))

(define (cancelled-ids)
  (map (lambda (m) (lsp-test/servers:ref m "params" "id")) (lsp-test/servers:of-method "lens" "$/cancelRequest")))

(test "a request for lenses that a newer one replaces before its answer is cancelled, and the newer answer is drawn"
  (view-top!)
  (configure! `(hold "lenses" ,(vector (lens 0 "Old" "fake.old"))) resolved)
  (let ([asked (count "textDocument/codeLens")])
    (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-5") ("method" . "workspace/codeLens/refresh")))
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))
    (let ([first (lsp-test/servers:ref (lsp-test/servers:last-of "lens" "textDocument/codeLens") "id")])
      (configure! `(hold "lenses" ,first-lenses) resolved)
      (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-6") ("method" . "workspace/codeLens/refresh")))
      (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 2))
      (test-runner:wait-until (lambda () (member first (cancelled-ids))))))
  ;; The screen already shows these lenses with the lens resolved, so the
  ;; newer answer's lens is resolved under another title, or the screen
  ;; from before the answer would pass for it.
  (configure! first-lenses (resolved-titled "Run again"))
  (lsp:notify c "fake/release" '(("key" . "lenses")))
  (let ([newer '(((button "Evaluate") (button "Subscribe")) ((button "Run again")) ((button "Evaluate"))
                 ((label "reactor · 0 runs") (label "3 references")))])
    (check-equal? newer (rows-become newer)))
  (configure! first-lenses resolved))

(lsp-test/servers:configure! "lens2"
  '(capabilities ("textDocumentSync" . 2) ("codeLensProvider" . #t))
  `(responses ("textDocument/codeLens" . #(,(lens 0 "Two" "fake.two"))))
  '(name . "lens2"))

(define port2 (lsp-test/servers:listen! "lens2" "127.0.0.1"))

(lsp:define-server lenser2 (lsp:make-tcp-contact "127.0.0.1" port2))

(define (row-of-first-line) (car (rows)))

(test "two connections' lenses of one line share its row, in the order the buffer's language lists the servers"
  (tables:set! lsp:language-servers "fakelang" (list lenser lenser2))
  (buffers:with-buffer b (lsp:ensure-now))
  (lsp-test/servers:wait-for "lens2" "textDocument/codeLens")
  (test-runner:wait-until (lambda () (equal? '((button "Evaluate") (button "Subscribe") (button "Two")) (row-of-first-line))))
  (tables:set! lsp:language-servers "fakelang" (list lenser2 lenser))
  (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-7") ("method" . "workspace/codeLens/refresh")))
  (test-runner:wait-until (lambda () (equal? '((button "Two") (button "Evaluate") (button "Subscribe")) (row-of-first-line))))
  (tables:set! lsp:language-servers "fakelang" (list lenser))
  (buffers:with-buffer b (lsp:ensure-now))
  (check-equal? drawn (rows-become drawn)))

(test "with code-lens among the buffer's ignored capabilities, the lenses go at the next answer and none is asked for"
  (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities code-lens)))
  (let ([asked (count "textDocument/codeLens")] [changed (count "textDocument/didChange")])
    (buffers:replace! b 1 1 "y")
    (lsp-test/servers:wait-for "lens" "textDocument/didChange" (+ changed 1))
    (check-equal? '() (rows-become '()))
    (check-equal? asked (count "textDocument/codeLens")))
  (buffers:with-buffer b (options:unset-local! lsp:ignored-capabilities)))

(test "the lenses go when the connection ends"
  (buffers:with-buffer b (options:unset-local! lsp:ignored-capabilities))
  (lsp-test/servers:send! c '(("jsonrpc" . "2.0") ("id" . "refresh-4") ("method" . "workspace/codeLens/refresh")))
  (check-equal? drawn (rows-become drawn))
  (lsp:disconnect c)
  (check-equal? '() (rows-become '())))

(define long-path (string-append project "/long.fk"))

(lsp-test/servers:write-file! long-path
  (apply string-append (map (lambda (n) (string-append "(line " (number->string n) ")\n")) (iota 2000))))

(define (unresolved-at line)
  `(("range" ("start" ("line" . ,line) ("character" . 0)) ("end" ("line" . ,line) ("character" . 0))) ("data" . ,line)))

(define (resolves-of line)
  (filter (lambda (m) (eqv? line (lsp-test/servers:ref m "params" "data"))) (lsp-test/servers:of-method "lens" "codeLens/resolve")))

(define (resolve-ids)
  (map (lambda (m) (lsp-test/servers:ref m "id")) (lsp-test/servers:of-method "lens" "codeLens/resolve")))

(test "only the lenses the view draws are resolved, and the others once it draws them"
  (configure! (vector (unresolved-at 0) (unresolved-at 1500)) resolved)
  (let* ([asked (count "textDocument/codeLens")] [long (lsp-test/servers:visit! long-path)])
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))
    (test-runner:wait-until (lambda () (pair? (resolves-of 0))))
    (test-user:settle)
    (check-equal? '() (resolves-of 1500))
    (views:set-point! (lsp-test/servers:view) (document:line-start (buffers:document long) 1501))
    (test-user:settle)
    (test-runner:wait-until (lambda () (pair? (resolves-of 1500))))))

(test "a resolve still waiting when the lenses are asked for again is cancelled"
  (configure! (vector (unresolved-at 1500)) `(hold "resolving" ,resolved))
  (let ([long-c (car (lsp:buffer-connections (views:buffer (lsp-test/servers:view))))] [resolving (length (resolve-ids))])
    (lsp-test/servers:send! long-c '(("jsonrpc" . "2.0") ("id" . "refresh-8") ("method" . "workspace/codeLens/refresh")))
    (test-runner:wait-until (lambda () (> (length (resolve-ids)) resolving)))
    (let ([waiting (car (last-pair (resolve-ids)))])
      (lsp-test/servers:send! long-c '(("jsonrpc" . "2.0") ("id" . "refresh-9") ("method" . "workspace/codeLens/refresh")))
      (test-runner:wait-until (lambda () (member waiting (cancelled-ids)))))
    (lsp:notify long-c "fake/release" '(("key" . "resolving")))
    (lsp:disconnect long-c)))

(define indented-path (string-append project "/indented.fk"))

(lsp-test/servers:write-file! indented-path "(a\n    (b)\n\t(c)\n  \n(d)\n")

(define (indents)
  (test-user:settle)
  (map (lambda (row) (test-user:element-attribute row "style")) (test-user:elements (test-user:screen) "ui-button-row")))

(test "a lens row starts at its line's first non-blank column, a tab counted to the buffer's tab width; over a line of blanks alone it starts at the line's start"
  (configure! (vector (lens 0 "Evaluate" "fake.evaluate") (lens 1 "Evaluate" "fake.evaluate") (lens 2 "Evaluate" "fake.evaluate")
                      (lens 3 "Evaluate" "fake.evaluate"))
              resolved)
  (let ([asked (count "textDocument/codeLens")] [expected '(#f "--ui-button-row-indent:4" "--ui-button-row-indent:8" #f)])
    (lsp-test/servers:visit! indented-path)
    (lsp-test/servers:wait-for "lens" "textDocument/codeLens" (+ asked 1))
    (test-runner:wait-until (lambda () (equal? expected (indents))))
    (check-equal? expected (indents))))
