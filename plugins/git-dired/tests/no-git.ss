#!tuna
(import (tuna) (test) (test-runner) (test-user) (layout) (options) (dired) (git) (git-dired) (git-test repositories))

(git-test/repositories:sample! "repo")

(options:set! git:program "no-such-git")

(test "with a git that cannot start, a folder of a repository is listed and nothing is reported"
  (check-equal? '()
    (map condition-message
      (test-runner:reports-during
        (lambda ()
          (layout:switch-to-buffer (dired:visit (git-test/repositories:path "repo")))
          (test-user:settle))))))
