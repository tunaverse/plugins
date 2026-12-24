#!tuna
(import (tuna) (test) (test-runner) (hooks) (options) (tables) (files) (files-test trash) (lsp) (lsp-test servers))

(lsp:define-server types (lsp-test/servers:fake-command "types"))

(lsp-test/servers:configure! "types" '(capabilities ("textDocumentSync" . 2)) '(responses) '(name . "types"))

(tables:set! lsp:language-servers "fakelang" (list types))

(hooks:add! lsp-test/servers:fake-mode-hook lsp:ensure)

(define (path name) (string-append lsp-test/servers:project "/" name))

(lsp-test/servers:write-file! (path "a.fk") "total = 1\n")

(lsp-test/servers:visit! (path "a.fk"))

(lsp-test/servers:wait-for "types" "textDocument/didOpen")

(define (answer-to-deletion id name)
  (lsp-test/servers:send! (car (lsp:connections))
    `(("jsonrpc" . "2.0") ("id" . ,id) ("method" . "workspace/applyEdit")
      ("params" ("edit" ("documentChanges" . ,(vector `(("kind" . "delete") ("uri" . ,(lsp:path->uri (path name))))))))))
  (test-runner:wait-until (lambda () (lsp-test/servers:answered "types" id)))
  (lsp-test/servers:ref (lsp-test/servers:answered "types" id) "result"))

(options:set! lsp:confirm-edits (lsp:confirmation never))

(test "a server's edit that deletes a file or a folder moves it to the trash, or deletes it while files:delete-by-moving-to-trash? is #f"
  (lsp-test/servers:write-file! (path "trashed.fk") "x\n")
  (lsp-test/servers:write-file! (path "folder/inside.fk") "x\n")
  (check-equal? '(("applied" . #t)) (answer-to-deletion "d1" "trashed.fk"))
  (check-equal? '(("applied" . #t)) (answer-to-deletion "d2" "folder"))
  (check-equal? '(#f #f #t #t)
    (append (map file-exists? (map path '("trashed.fk" "folder"))) (map files-test/trash:holds? '("trashed.fk" "folder/inside.fk"))))
  (options:set! files:delete-by-moving-to-trash? #f)
  (lsp-test/servers:write-file! (path "outright.fk") "x\n")
  (check-equal? '(("applied" . #t)) (answer-to-deletion "d3" "outright.fk"))
  (options:unset! files:delete-by-moving-to-trash?)
  (check-equal? '(#f #f) (list (file-exists? (path "outright.fk")) (files-test/trash:holds? "outright.fk"))))

(test "an edit that deletes a file that is gone answers that it was not applied, and why, with either"
  (for-each
    (lambda (trash? id)
      (options:set! files:delete-by-moving-to-trash? trash?)
      (check-equal? `(("applied" . #f) ("failureReason" . ,(format "failed for ~a: no such file or directory" (files:abbreviated-path (path "none.fk")))))
        (answer-to-deletion id "none.fk")))
    '(#t #f) '("d4" "d5"))
  (options:unset! files:delete-by-moving-to-trash?))
