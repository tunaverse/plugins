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
