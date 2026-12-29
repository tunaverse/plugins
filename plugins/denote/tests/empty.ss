#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (layout) (files) (files-test) (minibuffer)
        (completion) (completion-test picking) (denote) (denote notes) (denote-test commands))

(denote-test/commands:setup!)

(layout:switch-to-buffer (buffers:make "*start*" ""))

(test "with no notes denote:find of an empty title does nothing"
  (denote-test/commands:prompt-with "C-c n f")
  (check-equal? '() (completion-test/picking:choices))
  (denote-test/commands:finish! "RET" denote:find)
  (check-equal? "*start*" (buffers:name (denote-test/commands:current)))
  (check-equal? '() (files:buffers))
  (check-equal? '() (files-test:folder-files "~/n")))
