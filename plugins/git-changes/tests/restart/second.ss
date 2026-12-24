#!tuna
(import (tuna) (test) (test-user) (test-runner) (sidebar) (git-changes) (git-commit) (git-status-test) (git-changes-test))

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer))

(define (visit! name)
  (git-changes-test:visit! (string-append name "/a.txt"))
  (git-changes-test:show!)
  (git-changes-test:go-to-box!))

(test "each repository has its draft"
  (visit! "drafted")
  (check-equal? '("Half" "Commit") (list (git-changes-test:box-text) (git-changes-test:step))))

(test "the message whose commit was never made is in its box and in the history"
  (visit! "hanging")
  (check-equal? '("In flight" "base\n\n" #t)
                (list (git-changes-test:box-text) (git-changes-test:last-message "hanging") (and (member "In flight" (git-commit:messages)) #t))))

(test "the amend goes on where it was, and its draft comes back after it"
  (visit! "amended")
  (check-equal? '("base more" "Amend") (list (git-changes-test:box-text) (git-changes-test:step)))
  (git-changes-test:press! "C-c C-c")
  (check-equal? '("base more\n\n" "Aside") (list (git-changes-test:last-message "amended") (git-changes-test:box-text))))

(test "a reword that keeps the committer date keeps it after the restart"
  (visit! "dated")
  (check-equal? '("base, dated" "Reword") (list (git-changes-test:box-text) (git-changes-test:step)))
  (git-changes-test:press! "C-c C-c")
  (check-equal? '("base, dated 1700000000") (git-changes-test:log-lines "dated" "-1" "--format=%s %ct")))
