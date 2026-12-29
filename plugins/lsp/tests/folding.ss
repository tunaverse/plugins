#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (buffers) (document) (views) (files)
        (folding) (markdown) (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(lsp:define-server folds (lsp-test/servers:fake-command "folds"))

(define (range line character last end . properties)
  (append `(("startLine" . ,line) ("endLine" . ,last))
          (if character `(("startCharacter" . ,character)) '())
          (if end `(("endCharacter" . ,end)) '())
          properties))

;; The docs block names its characters and summary; the comment names
;; neither; the last range hides no line break.
(define ranges
  (vector (range 0 10 2 0 '("kind" . "docs") '("collapsedText" . "Adds two"))
          (range 2 3 4 0)
          (range 5 #f 6 #f '("kind" . "comment"))
          (range 1 0 1 2)))

(define (configure! answer)
  (lsp-test/servers:configure! "folds"
    '(capabilities ("textDocumentSync" . 2) ("foldingRangeProvider" . #t))
    `(responses ("textDocument/foldingRange" . ,answer))
    '(name . "folds")))

(configure! ranges)

(tables:set! lsp:language-servers "fakelang" (list folds))
(tables:set! lsp:language-servers "markdown" (list folds))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define path (string-append lsp-test/servers:project "/add.fk"))

(define text "fn add() {\n  docs\n} {\n  body\n}\n# comment\n# more\n")

(lsp-test/servers:write-file! path text)

(define b (lsp-test/servers:visit! path))

(lsp-test/servers:wait-for "folds" "textDocument/didOpen")

(define (view) (lsp-test/servers:view))

(define (connection) (car (lsp:buffer-connections b)))

(define (drawn)
  (let* ([doc (buffers:document b)] [n (document:length doc)] [all (buffers:text-between doc 0 n)])
    (let loop ([p 0] [i 0] [acc '()] [hiding? #f])
      (if (= p n)
          (apply string-append (reverse acc))
          (let ([hidden? (exists (lambda (f) (and (<= (car f) p) (< p (cdr f)))) (views:folds-at (view) p))]
                [t (document:token doc p)])
            (if (char? t)
                (loop (+ p 1) (+ i 1)
                      (cond [(not hidden?) (cons (string t) acc)] [hiding? acc] [else (cons "…" acc)])
                      hidden?)
                (loop (+ p 1) i acc hiding?)))))))

(define (labels)
  (map views:fold-label (list-sort (lambda (x y) (< (views:fold-start x) (views:fold-start y))) (views:folds (view)))))

(test "initialize offers folding by characters with collapsed texts, and a refresh of folding ranges"
  (let ([initialize (lsp-test/servers:last-of "folds" "initialize")])
    (check-equal? (list #f #t #t)
      (map (lambda (keys) (apply lsp-test/servers:ref initialize "params" "capabilities" keys))
           '(("textDocument" "foldingRange" "lineFoldingOnly")
             ("textDocument" "foldingRange" "foldingRange" "collapsedText")
             ("workspace" "foldingRange" "refreshSupport"))))))

(test "a server's ranges are blocks of its kinds, with its summaries, folded at its characters or else at its lines' ends"
  (folding:hide-kind! (view) 'docs)
  (check-equal? "fn add() {…} {\n  body\n}\n# comment\n# more\n" (drawn))
  (check-equal? '("Adds two") (labels))
  (folding:hide-kind! (view) 'comment)
  (check-equal? "fn add() {…} {\n  body\n}\n# comment…\n" (drawn))
  (folding:show-kind! (view) 'docs)
  (folding:show-kind! (view) 'comment)
  (check-equal? text (drawn)))

(test "C-c @ C-M-h hides a server's blocks, and a server that answers null leaves them as they are"
  (buffers:with-buffer b (options:set-local! folding:mode #t))
  (test-user:settle)
  (lsp-test/servers:press-until-ended! "C-c @ C-M-h" folding:hide-all-blocks)
  (check-equal? "fn add() {…} {…}\n# comment…\n" (drawn))
  (configure! 'null)
  (lsp-test/servers:press-until-ended! "C-c @ C-M-h" folding:hide-all-blocks)
  (folding:hide-kind! (view) 'docs)
  (check-equal? "fn add() {…} {…}\n# comment…\n" (drawn))
  (configure! ranges)
  (lsp-test/servers:press-until-ended! "C-c @ C-M-s" folding:show-all-blocks)
  (check-equal? text (drawn)))

(test "a refresh of folding ranges gives hidden blocks the server's new summaries"
  (folding:show-kind! (view) 'docs)
  (folding:hide-kind! (view) 'docs)
  (configure! (vector (range 0 10 2 0 '("kind" . "docs") '("collapsedText" . "Adds any two"))))
  (lsp-test/servers:send! (connection) '(("jsonrpc" . "2.0") ("id" . "refresh") ("method" . "workspace/foldingRange/refresh")))
  (test-runner:wait-until (lambda () (equal? '("Adds any two") (labels))))
  (check-equal? "fn add() {…} {\n  body\n}\n# comment\n# more\n" (drawn))
  (check (lsp-test/servers:answered "folds" "refresh"))
  (configure! ranges))

(test "with folding-range among lsp:ignored-capabilities, the server is not asked"
  (folding:show-kind! (view) 'docs)
  (let ([asked (length (lsp-test/servers:of-method "folds" "textDocument/foldingRange"))])
    (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities folding-range)))
    (folding:hide-kind! (view) 'docs)
    (check-equal? text (drawn))
    (check-equal? asked (length (lsp-test/servers:of-method "folds" "textDocument/foldingRange")))
    (buffers:with-buffer b (options:set-local! lsp:ignored-capabilities (lsp:capabilities)))))

(test "in a Markdown buffer markdown's own blocks are folded, whatever the server answers"
  (let ([markdown-path (string-append lsp-test/servers:project "/list.md")])
    (lsp-test/servers:write-file! markdown-path "- one\n  more\n\nlast line\nmore\n")
    (let ([m (lsp-test/servers:visit! markdown-path)])
      (buffers:with-buffer m (lsp:ensure) (options:set-local! folding:mode #t))
      (lsp-test/servers:wait-for "folds" "textDocument/didOpen" 2)
      (test-user:settle)
      (lsp-test/servers:press-until-ended! "C-c @ C-M-h" folding:hide-all-blocks)
      (check-equal? '(1) (list (length (views:folds (view)))))
      (check-equal? (list (+ 1 (string-length "- one"))) (map views:fold-start (views:folds (view)))))))
