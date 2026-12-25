#!tuna
(import (tuna) (test) (test-runner) (test-user) (files) (layout) (options) (git) (git-changes)
        (git-test repositories) (git-changes-test))

(git-changes-test:init! "repo" "a.txt")

(options:set! git:program "no-such-git")

(test "with a git that cannot start, the source-control panel following a file of a repository reports nothing"
  (check-equal? '()
    (map condition-message
      (test-runner:reports-during
        (lambda ()
          (git-changes:show)
          (layout:switch-to-buffer (files:visit (git-changes-test:path "repo/a.txt")))
          (test-user:settle))))))
