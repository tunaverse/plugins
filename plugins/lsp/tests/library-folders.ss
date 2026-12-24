#!tuna
(import (tuna) (test) (test-runner) (test-user) (hooks) (tables) (files) (plugins) (processes) (chez-scheme) (lsp) (lsp-test servers))

(define (inside . parts) (fold-left (lambda (path part) (string-append path "/" part)) lsp-test/servers:home parts))

(define bin (inside "bin"))
(define loose (inside "loose"))
(define checkout (inside "checkout"))
(define other (inside "other"))
;; As dotfiles hold one, below their root.
(define configured (path-parent (path-parent (plugins:configuration-file))))

;; Stands in for czlsp on PATH, so the description under test is the
;; plugin's own.
(lsp-test/servers:write-file! (string-append bin "/czlsp")
  (format "#!/bin/sh\nexec~{ '~a'~}\n" (lsp-test/servers:fake-command "czlsp")))
(processes:run "chmod" (list "+x" (string-append bin "/czlsp")) "" (processes:options))
(putenv "PATH" (string-append bin ":" (getenv "PATH")))

(lsp-test/servers:write-file! (string-append loose "/a.ss") "#!tuna\n")
(lsp-test/servers:write-file! (string-append checkout "/.git/HEAD") "")
(lsp-test/servers:write-file! (string-append checkout "/plugins/alpha/src/alpha.sls") "#!tuna\n(plugin alpha)\n")
(lsp-test/servers:write-file! (string-append other "/.git/HEAD") "")
(lsp-test/servers:write-file! (string-append other "/b.ss") "")
(lsp-test/servers:write-file! (string-append configured "/.git/HEAD") "")

(hooks:add! chez-scheme:mode-hook lsp:ensure)

(lsp-test/servers:visit! (string-append loose "/a.ss"))
(lsp-test/servers:wait-for "czlsp" "initialize")

(define (answer id folder)
  (lsp-test/servers:send! (car (lsp:connections))
    `(("jsonrpc" . "2.0") ("id" . ,id) ("method" . "workspace/configuration")
      ("params" ("items" . #((("section" . "czlsp") ("scopeUri" . ,(lsp:path->uri folder))))))))
  (test-runner:wait-until (lambda () (lsp-test/servers:answered "czlsp" id)))
  (let ([settings (vector-ref (lsp-test/servers:ref (lsp-test/servers:answered "czlsp" id) "result") 0)])
    (map (lambda (entry) (cons (car entry) (vector->list (cdr entry)))) settings)))

(define running (plugins:library-folders))

(test "czlsp is given this Tuna's folders only for files in a language, in a folder of no project and in another project"
  (check-equal? `(("languageLibraryDirectories" . ,running)) (answer "loose" loose))
  (check-equal? `(("languageLibraryDirectories" . ,running)) (answer "other" other)))

(test "a folder of plugins is given its own folders, and the one that holds the configuration this Tuna's, for every file"
  (let ([given (answer "checkout" checkout)])
    (check-equal? '("libraryDirectories") (map car given))
    (check (member (string-append checkout "/plugins/alpha/src") (cdar given))))
  (check-equal? `(("libraryDirectories" . ,running)) (answer "configured" configured)))

(test "a module loaded from a folder Tuna did not search has czlsp told to ask again"
  (define (told)
    (length (filter (lambda (m) (equal? (lsp-test/servers:ref m "method") "workspace/didChangeConfiguration"))
              (lsp-test/servers:received "czlsp"))))
  (let ([before (told)] [folder (inside "later")])
    (lsp-test/servers:write-file! (string-append folder "/later.sls") "#!tuna\n(plugin later)\n")
    (library-directories (append (library-directories) (list (cons folder (inside "later-compiled")))))
    (eval '(import (later)) (interaction-environment))
    (test-runner:wait-until (lambda () (> (told) before)))
    (lsp:shutdown-all)))
