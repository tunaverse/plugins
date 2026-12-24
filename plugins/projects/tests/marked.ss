#!tuna
(import (tuna) (test) (test-remote) (projects) (projects-test trees))

(define (violation thunk)
  (guard (c [(assertion-violation? c) (list (condition-who c) (condition-message c))])
    (thunk)
    'no-violation))

(projects-test/trees:write-file! "mod/go.mod" "module mod\n")
(projects-test/trees:run! "" "mkdir" "-p" "mod/a/b")

(for-each
  (lambda (path)
    (test (string-append "projects:find-marked gives the nearest folder up holding one of some file names, ending in /, or #f, from " (path ""))
      (check-equal? (path "mod/") (projects:find-marked (path "mod/a/b") '("go.mod" "Cargo.toml")))
      (check-equal? #f (projects:find-marked (path "mod/a/b") '("no-such-marker")))
      (check-equal? (list (path "mod/") #f (path "mod/")) (projects:find-marked (map path '("mod/a" "" "mod")) '("go.mod")))))
  (list projects-test/trees:path (lambda (name) (test-remote:there (projects-test/trees:path name)))))

(test "projects:find-marked checks its arguments"
  (check-equal? '(projects:find-marked "not an absolute path") (violation (lambda () (projects:find-marked "mod" '("go.mod")))))
  (check-equal? '(projects:find-marked "not a list of file names")
    (violation (lambda () (projects:find-marked (projects-test/trees:path "") '("a/b"))))))
