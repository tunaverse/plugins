#!tuna
(import (tuna) (test) (test-runner) (projects) (test-remote))

(define said "A program that is not held, not yet on another computer: ")

(test "a listing of a project on another computer says that it cannot be made, and ends"
  (for-each
    (lambda (lister)
      (let* ([told '()] [root (test-remote:there (string-append (getenv "HOME") "/"))]
             [reports (test-runner:reports-during
                        (lambda ()
                          (projects:list-files (projects:make-project root lister) (lambda (files) (set! told (cons files told))))
                          (test-runner:wait-until (lambda () (pair? told)))))])
        (check-equal? (list (eof-object)) told)
        (check-equal? (list (string-append said root)) (map condition-message reports))))
    (list projects:list-with-git projects:list-with-find)))
