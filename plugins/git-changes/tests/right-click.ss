#!tuna
(import (tuna) (test) (test-user) (web) (keys) (files) (actions) (git-changes) (git-changes-test))

(define (right-click! element) (test-user:click-element! (git-changes-test:part element "ui-tree-label") "<mouse-3>"))

(define (prompt) (keys:reading-prompt (test-user:client)))

(test "a right click on a changed file reads an action on that file, with point on its row"
  (git-changes-test:init! "repo" "one.txt" "two.txt")
  (git-changes-test:edit! "repo/one.txt")
  (git-changes-test:edit! "repo/two.txt")
  (git-changes-test:visit! "repo/two.txt")
  (git-changes-test:show!)
  (git-changes-test:go! 'changes "one.txt")
  (right-click! (git-changes-test:row-element 'changes "two.txt"))
  (check-equal? (list (format "Act on ~a: " (files:abbreviated-path (git-changes-test:path "repo/two.txt"))) '(changes "two.txt"))
                (list (prompt) (git-changes-test:at)))
  (test-user:press! "C-g")
  (check-equal? #f (prompt)))
