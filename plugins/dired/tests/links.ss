#!tuna
(import (tuna) (test) (test-user) (options) (ask) (files attributes) (views) (buffers) (layout) (dired) (dired-test))

(for-each (lambda (name) (dired-test:touch! (string-append "l/" name) "x\n")) '("a.txt" "b.txt" "to/c.txt"))

(define b (dired:visit (dired-test:home-path "l")))
(define to (dired:visit (dired-test:home-path "l/to")))

(layout:switch-to-buffer b)

(test "S links the marked entries in a folder, where a listing shows them marked Y, and the originals keep their marks"
  (dired-test:goto! "a.txt")
  (test-user:press! "m m")
  (options:set! ask:file-name-reader (dired-test:answer "~/l/to/"))
  (check-equal? "Linked 2 files" (dired-test:press-for-message! "S"))
  (check-equal? '(("  ." "  .." "Y a.txt" "Y b.txt" "  c.txt") ("  ." "  .." "* a.txt" "* b.txt" "  to")) (list (dired-test:lines to) (dired-test:lines b)))
  (check-equal? (dired-test:home-path "l/a.txt") (file-attributes-target (read-file-attributes (dired-test:home-path "l/to/a.txt")))))
