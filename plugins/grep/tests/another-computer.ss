#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (files) (layout) (completion) (minibuffer) (grep) (completion-test sessions) (completion-test picking) (test-remote))

(define file (string-append (getenv "HOME") "/a.txt"))
(call-with-output-file file (lambda (p) (put-string p "needle\n")))

(test "a search beside a file on another computer says that it cannot be made, and ends"
  (layout:switch-to-buffer (files:visit (test-remote:there file)))
  (let ([reports (test-runner:reports-during
                   (lambda ()
                     (test-user:press! "M-s r")
                     (test-runner:wait-until minibuffer:current-prompt)
                     (test-user:type! "needle"))
                   1)])
    (check-equal? "A program that is not held, not yet on another computer: " (substring (condition-message (car reports)) 0 57))
    (test-runner:wait-until (lambda () (not (completion:session-busy? (completion-test/picking:session)))))
    (completion-test/picking:quit!)))
