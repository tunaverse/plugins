#!tuna
(import (test) (test-runner))
(import (file-tree))

(define home (string-append (getenv "HOME") "/restarted"))

(define (passes file) (passes-in home file))

(define (passes-in home file)
  (let-values ([(status errors) (test-runner:run-file file home)])
    (check-equal? 0 status)
    (check-equal? "" errors)))

(test "a restart brings back the pinned folders, the open folders that still exist and the closed roots, and a tree never drawn reads nothing"
  (for-each passes '("restart/first.ss" "restart/second.ss" "restart/third.ss")))

(test "folders open below one that Tuna was still reading as it ended are open at the next start"
  (for-each (lambda (file) (passes-in (string-append (getenv "HOME") "/slow") file))
            '("restart/slow-first.ss" "restart/slow-second.ss" "restart/slow-third.ss")))
