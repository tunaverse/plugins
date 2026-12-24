#!tuna
(import (test) (test-runner))

(define (passes . files)
  (let ([home (string-append (getenv "HOME") "/" (path-root (path-last (car files))))])
    (for-each
      (lambda (file)
        (let-values ([(status errors) (test-runner:run-file file home)])
          (check-equal? 0 status)
          (check-equal? "" errors)))
      files)))

(test "a restart keeps the sidebar's width, the order of its tabs and the panel open, with every tab where the user left it"
  (passes "restart/first.ss" "restart/second.ss"))

(test "an item's tab the user closed comes back at the next start, after the others"
  (passes "restart/closed-first.ss" "restart/closed-second.ss"))

(test "an item whose buffer the user's own view shows at start gets its tab, and the user's view stays"
  (passes "restart/elsewhere-first.ss" "restart/elsewhere-second.ss"))

(test "a sidebar saved collapsed starts collapsed, with the panel in front that was, though the configuration gained an item"
  (passes "restart/collapsed-first.ss" "restart/collapsed-second.ss"))
