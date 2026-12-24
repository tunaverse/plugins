#!tuna
(import (tuna) (test) (test-user) (ui) (git-status-test) (git-test repositories) (git-changes) (git-changes-test))

(define (count) (length (ui:tree-rows (git-changes-test:panel))))

(git-changes-test:init! "many")
(git-test/repositories:run! "many" "sh" "-c"
  "for d in $(seq 1 100); do mkdir -p src/dir$d; for f in $(seq 1 50); do echo x > src/dir$d/file$f.py; done; done; git add .; git commit -qm files; for f in src/*/*.py; do echo y >> $f; done")

(test "5,000 changed files open, and staging one or all of them leaves the rest in place"
  (git-changes-test:visit! "many/src/dir1/file1.py")
  (git-changes-test:show!)
  (check-equal? 5001 (count))
  (git-changes-test:go! 'changes "src/dir50/file25.py")
  (git-changes-test:press! "s")
  (check-equal? '((changes "src/dir50/file26.py") ("Staged" "file25.py")) (list (git-changes-test:at) (car (git-changes-test:groups))))
  (let ([row (find (lambda (e) (git-status-test:contains? (test-user:element-text e) "file30.py")) (git-changes-test:row-elements))])
    (test-user:click-element! (find (lambda (b) (equal? "Stage" (test-user:element-attribute b "aria-label"))) (test-user:elements row "ui-action"))))
  (git-changes-test:settle!)
  (check-equal? '((changes "src/dir50/file26.py") ("Staged" "file25.py" "file30.py")) (list (git-changes-test:at) (car (git-changes-test:groups))))
  (git-changes-test:go! 'changes)
  (git-changes-test:press! "s")
  (check-equal? '(5001 1) (list (count) (length (git-changes-test:groups)))))
