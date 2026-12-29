#!tuna
(import (tuna) (test) (options) (ask) (files-test) (denote notes))

;; Nothing here pauses before the first test, so the folders have not been
;; read yet.
(files-test:folder! "~/Documents")
(files-test:folder! "~/Documents/notes")
(files-test:write-text! "~/Documents/notes/20240101T000000--first.md" "x\n")

(test "a command that needs notes before the folders are read waits and says Reading notes…"
  (check-equal? #f (denote/notes:cached))
  (files-test:take-said!)
  (check-equal? '("first") (map denote/notes:note-title (denote/notes:notes)))
  (check-equal? '("Reading notes…") (files-test:take-said!))
  (check-equal? '("first") (map denote/notes:note-title (denote/notes:cached))))

(test "the options' defaults"
  (check-equal? '("~/Documents/notes/") (denote/notes:folders))
  (check-equal? 'markdown-yaml (denote/notes:file-type))
  (check-equal? '(() #t #t () () () #f ask)
                (list (denote/notes:known-keywords) (denote/notes:infer-keywords?) (denote/notes:sort-keywords?)
                      (denote/notes:excluded-folders) (denote/notes:excluded-files) (denote/notes:templates)
                      (denote/notes:save-new?) (denote/notes:update-link-text))))

(test "an option refuses a value of the wrong shape"
  (check-raises assertion-violation? (options:set! denote/notes:folders '()))
  (check-raises assertion-violation? (options:set! denote/notes:folders '("relative/notes")))
  (check-raises assertion-violation? (options:set! denote/notes:folders '("/ssh:box:/notes")))
  (check-raises assertion-violation? (options:set! denote/notes:file-type 'html))
  (check-raises assertion-violation? (options:set! denote/notes:templates '(("a" . "x") ("a" . "y")))))
