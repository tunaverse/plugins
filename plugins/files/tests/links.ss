#!tuna
(import (tuna) (test) (test-runner) (buffers) (files) (files-test))

(test "saving a file that became a symbolic link after it was visited writes the link's target and keeps the link"
  (files-test:write-text! "~/init.txt" "old\n")
  (let ([b (files:visit "~/init.txt")])
    (files-test:folder! "~/dotfiles")
    (files-test:write-text! "~/dotfiles/init.txt" "old\n")
    (delete-file (files-test:expand "~/init.txt"))
    (files-test:symlink! "dotfiles/init.txt" "~/init.txt")
    (buffers:replace! b 1 1 "new ")
    (files:save-buffer b)
    (check-equal? '(#t "new old\n") (list (files-test:symlink? "~/init.txt") (files-test:read-text "~/dotfiles/init.txt")))))
