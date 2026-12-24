#!tuna
(import (tuna) (test) (test-runner) (test-user) (files) (layout) (options) (git) (git-branches) (git-test repositories))

(git-test/repositories:sample! "repo")

(options:set! git:program "no-such-git")

(test "with a git that cannot start, a file visited in a repository reports nothing"
  (check-equal? '()
    (map condition-message
      (test-runner:reports-during
        (lambda ()
          (layout:switch-to-buffer (files:visit (git-test/repositories:path "repo/b.txt")))
          (test-user:settle))))))
