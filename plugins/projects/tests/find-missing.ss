#!tuna
(import (tuna) (test) (test-runner) (options) (processes) (timers) (projects) (projects-test trees))

(projects-test/trees:make!)

(define path (getenv "PATH"))

;; Not a dynamic-wind, whose winders run at each pause, so the PATH would be
;; whole again while processes looks for find.
(define (without-find thunk)
  (putenv "PATH" (projects-test/trees:path "no-programs"))
  (thunk)
  (putenv "PATH" path))

(define (listed-both folder)
  (let* ([by-find (projects-test/trees:listed-in folder)]
         [by-walk #f]
         [reported (test-runner:reports-during
                     (lambda () (without-find (lambda () (set! by-walk (projects-test/trees:listed-in folder))))))])
    (check-equal? '() (map condition-message reported))
    (check-equal? by-find by-walk)
    by-walk))

(test "where find cannot start, a project that is not a git repository lists what find lists, and nothing is reported"
  (projects-test/trees:run! "hg-thing" "ln" "-s" "sub" "link-to-folder")
  (projects-test/trees:run! "hg-thing" "ln" "-s" "missing" "broken-link")
  (projects-test/trees:run! "hg-thing" "mkfifo" "pipe")
  (check-equal? '("a.txt" "link-to-file" "sub/b.txt") (listed-both "hg-thing"))
  (for-each
    (lambda (ignores)
      (options:with ([projects:extra-ignores ignores])
        (listed-both "hg-thing")))
    (list '("sub/") '("./sub/") '("sub") '("*.txt") '("s?b") '("*/b.txt") '("*")))
  (options:with ([projects:ignores '()])
    (listed-both "hg-thing"))
  (projects-test/trees:run! "hg-thing" "rm" "link-to-folder" "broken-link" "pipe"))

(define (superuser?)
  (let-values ([(status output errors) (processes:run "id" '("-u"))])
    (string=? "0\n" (utf8->string output))))

(if (superuser?)
    (test-runner:skip-test "a folder the walk cannot read is told, and the rest is listed" "root reads any folder")
    (test "a folder the walk cannot read is told, and the rest is listed"
      (projects-test/trees:write-file! "hg-thing/locked/x" "x\n")
      (chmod (projects-test/trees:path "hg-thing/locked") 0)
      (let* ([listed #f]
             [reported (test-runner:reports-during
                         (lambda () (without-find (lambda () (set! listed (projects-test/trees:listed-in "hg-thing"))))))])
        (chmod (projects-test/trees:path "hg-thing/locked") #o755)
        (check-equal? '("a.txt" "link-to-file" "sub/b.txt") listed)
        (check-equal? 1 (length reported)))))

(test "stopping a listing that walks delivers nothing more"
  (let ([deliveries 0])
    (without-find
      (lambda ()
        ((projects:list-files (projects:find (projects-test/trees:path "hg-thing"))
           (lambda (files) (set! deliveries (+ deliveries 1)))))
        (timers:sleep 0.5)))
    (check-equal? 0 deliveries)))
