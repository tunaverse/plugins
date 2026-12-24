#!tuna
(import (tuna) (test) (test-runner) (test-user) (buffers) (files) (layout) (options) (git) (conflicts) (diff-gutter)
        (git-file) (git-file-test) (git-test repositories))

(define repo (git-file-test:repository! "repo"))

(options:set! git:program "no-such-git")

(define (messages thunk)
  (map condition-message (test-runner:reports-during thunk)))

(test "with a git that cannot start, a file visited, saved and reverted reports nothing"
  (check-equal? '()
    (messages
      (lambda ()
        (let ([b (files:visit (git-test/repositories:path "repo/lib.py"))])
          (layout:switch-to-buffer b)
          (diff-gutter:current-hunks b)
          (buffers:insert! b 1 "x")
          (files:save-buffer b)
          (files:revert-from-file b)
          (test-user:settle))))))
