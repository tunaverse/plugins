#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (options) (tables) (timers) (views) (completion) (completion-popup)
        (lsp) (lsp-test servers))

(options:set! lsp:send-changes-delay 0.05)

(lsp:define-server resolving (lsp-test/servers:fake-command "resolving"))
(lsp:define-server listing (lsp-test/servers:fake-command "listing"))

(define (markdown value) `(("kind" . "markdown") ("value" . ,value)))

(define resolved `(("label" . "lazy") ("documentation" . ,(markdown "**resolved**"))))

(define (configure-resolving! resolve-answer)
  (lsp-test/servers:configure! "resolving"
    '(capabilities ("textDocumentSync" . 2) ("completionProvider" ("resolveProvider" . #t)))
    `(responses
       ("textDocument/completion" . #((("label" . "lazy"))
                                      (("label" . "plain") ("documentation" . "a plain text"))
                                      (("label" . "rich") ("documentation" . ,(markdown "*rich*")))
                                      (("label" . "text") ("documentation" ("kind" . "plaintext") ("value" . "no markup")))
                                      (("label" . "empty") ("documentation" . ""))
                                      (("label" . "slow"))))
       ("completionItem/resolve" . ,resolve-answer))))

(configure-resolving! resolved)

(lsp-test/servers:configure! "listing"
  '(capabilities ("textDocumentSync" . 2) ("completionProvider"))
  '(responses ("textDocument/completion" . #((("label" . "bare"))))))

(tables:set! lsp:language-servers "fakelang" (list resolving listing))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(lsp-test/servers:write-file! (string-append lsp-test/servers:project "/a.fk") "\n")

(lsp-test/servers:visit! (string-append lsp-test/servers:project "/a.fk"))

(lsp-test/servers:wait-for "resolving" "textDocument/didOpen")
(lsp-test/servers:wait-for "listing" "textDocument/didOpen")

(define (session) (views:call-with-view (lsp-test/servers:view) completion:current-session))

(define (complete!)
  (test-user:press! "C-M-i")
  (test-runner:wait-until (lambda () (let ([s (session)]) (and s (not (completion:session-busy? s)))))))

(define (match-of text)
  (let ([ms (completion:session-matches (session))])
    (let find ([k 0])
      (let ([m (completion:matches-ref ms k)])
        (if (string=? text (completion:text (session) m)) m (find (+ k 1)))))))

(define (documentation-of text) (completion:documentation (session) (match-of text)))

(define (resolves) (lsp-test/servers:of-method "resolving" "completionItem/resolve"))

(test "Tuna tells a server it takes Markdown or plain documentation for suggestions"
  (check-equal? '#("markdown" "plaintext")
    (lsp-test/servers:ref (lsp-test/servers:last-of "resolving" "initialize")
                          "params" "capabilities" "textDocument" "completion" "completionItem" "documentationFormat")))

(test "a suggestion's documentation is the item's, as plain text or Markdown, with nothing asked of the server"
  (complete!)
  (check-equal? '("a plain text" (markdown . "*rich*") "no markup")
                (map documentation-of '("plain" "rich" "text")))
  (check-equal? 0 (length (resolves))))

(test "a server that does not resolve is not asked, and its item with no documentation has none"
  (check-equal? #f (documentation-of "bare"))
  (check-equal? 0 (length (lsp-test/servers:of-method "listing" "completionItem/resolve"))))

(test "an item with no documentation or an empty one is asked about again, once"
  (check-equal? '((markdown . "**resolved**") (markdown . "**resolved**"))
                (list (documentation-of "lazy") (documentation-of "lazy")))
  (check-equal? 1 (length (resolves)))
  (check-equal? "lazy" (lsp-test/servers:ref (car (resolves)) "params" "label"))
  (check-equal? '(markdown . "**resolved**") (documentation-of "empty"))
  (check-equal? 2 (length (resolves))))

(test "a cancelled ask for documentation sends $/cancelRequest for its resolve"
  (configure-resolving! `(hold "resolve" ,resolved))
  (let ([task (spawn-task (lambda (restore) (documentation-of "slow")))])
    (lsp-test/servers:wait-for "resolving" "completionItem/resolve" 3)
    (cancel-task task)
    (lsp-test/servers:wait-for "resolving" "$/cancelRequest")
    (check-equal? (lsp-test/servers:ref (car (reverse (resolves))) "id")
                  (lsp-test/servers:ref (lsp-test/servers:last-of "resolving" "$/cancelRequest") "params" "id")))
  (test-user:press! "C-g"))
