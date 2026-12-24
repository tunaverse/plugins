#!tuna
(import (tuna) (test) (test-user) (options) (codicons) (git) (git-changes) (git-changes-test))

(git-changes-test:init! "plain" "a.txt")
(git-changes-test:edit! "plain/a.txt")
(git-changes-test:write! "plain/folder/b.txt" "x\n")

(define (icon-of group file)
  (map (lambda (e) (list (test-user:element-attribute e "data-icon") (test-user:element-attribute e "data-icon-set")))
       (test-user:elements-with (git-changes-test:part (git-changes-test:row-element group file) "git-changes-file") "data-icon")))

(test "with no set of file icons loaded, a file and a folder take the interface's icons"
  (options:set! git-changes:untracked (git:untracked-listing normal))
  (git-changes-test:visit! "plain/a.txt")
  (git-changes-test:show!)
  (check-equal? '((("file" "codicons:codicons")) (("folder" "codicons:codicons")))
                (list (icon-of 'changes "a.txt") (icon-of 'untracked "folder/"))))
