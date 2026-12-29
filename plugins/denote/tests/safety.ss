#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (files) (files-test)
        (keys) (commands) (ask) (minibuffer) (completion) (completion-test picking) (ui) (markdown) (auto-mode)
        (denote) (denote notes) (denote panel) (denote list) (denote-test commands))

(files-test:folder! "~/real")

(files-test:symlink! "~/real" "~/n")

(options:set! denote/notes:folders '("~/n"))

(keys:bind! keys:global "C-c n" denote:keymap)

(define said '())

(options:set! ask:message-writer (lambda (text) (set! said (cons text said))))

(define (take-said!)
  (let ([taken (reverse said)])
    (set! said '())
    taken))

(define (home name) (files-test:expand (string-append "~/n/" name)))

(define (write! name text) (files-test:write-text! (home name) text))

(write! "20240101T000000--here.md" "---\ntitle: \"Here\"\n---\n\n[to](denote:20240102T000000) and [secret](denote:20240104T000000)\n")
(write! "20240102T000000--twin.md" "---\ntitle: \"Twin\"\n---\n\n")
(write! "20240102T000000--other-twin.md" "---\ntitle: \"Other twin\"\n---\n\n")
(files-test:write-bytes! (home "20240104T000000--secret.org.gpg") #vu8(133 1 12 3))
(denote/notes:refresh!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(define (visit! name) (layout:switch-to-buffer (files:visit (home name))))

(define (here!)
  (layout:reset-layout)
  (visit! "20240101T000000--here.md"))

(define (no-secret-opened?)
  (check (not (files:buffer-visiting (home "20240104T000000--secret.org.gpg")))))

(test "in a note folder that is a symbolic link, denote:link offers every note but the current one"
  (here!)
  (denote-test/commands:prompt-with "C-c n l")
  (check-equal? #f (memp (lambda (row) (string=? (substring row 0 4) "Here")) (completion-test/picking:choices)))
  (denote-test/commands:quit!)
  (denote-test/commands:prompt-with "C-c n L")
  (denote-test/commands:type! "here")
  (denote-test/commands:finish! "RET" denote:link-all)
  (check-equal? '("No note matches here") (take-said!)))

(test "following a link whose identifier two files have says so"
  (here!)
  (views:set-point! (layout:selected-view) (let ([b (denote-test/commands:current)])
                                              (- (document:line-start (buffers:document b) 5) 0)))
  (take-said!)
  (test-user:press! "C-c C-o")
  (test-runner:wait-until
    (lambda () (member "2 files have identifier 20240102T000000; denote:duplicates lists them" said))))

(test "o and C-o in the panel do not open an encrypted note"
  (here!)
  (denote-test/commands:finish! "C-c n b" denote:backlinks)
  (test-user:press! "n")
  (for-each
    (lambda (key)
      (take-said!)
      (test-user:press! key)
      (test-runner:wait-until (lambda () (member "denote does not open encrypted notes" said)))
      (no-secret-opened?))
    '("C-o" "o")))

(test "C-o in the list does not open an encrypted note"
  (layout:reset-layout)
  (layout:switch-to-buffer (buffers:find "*start*"))
  (denote-test/commands:finish! "C-c n d" denote:list)
  (denote-test/commands:prompt-with "/")
  (denote-test/commands:type! "secret")
  (denote-test/commands:finish! "RET" denote:filter-list)
  (take-said!)
  (denote-test/commands:finish! "C-o" denote/list:show-note)
  (check-equal? '("denote does not open encrypted notes") (take-said!))
  (no-secret-opened?))
