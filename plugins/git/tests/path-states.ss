#!tuna
(import (tuna) (test) (test-runner) (git) (git-test repositories))

(define git! git-test/repositories:git!)

(define write! git-test/repositories:write-file!)

(define (repository name) (git:find-repository (git-test/repositories:path name)))

(define (fresh! name)
  (git! "" "init" "-q" "-b" "main" name)
  (write! (string-append name "/.gitignore") "*.log\nbuild/\n")
  (git! name "add" ".gitignore")
  (git! name "commit" "-qm" "base")
  (repository name))

(define (starts? s prefix) (and (>= (string-length s) (string-length prefix)) (string=? prefix (substring s 0 (string-length prefix)))))

(define urgency '(conflict modified added renamed type-changed untracked ignored))

(define (more-urgent a b)
  (cond [(not a) b] [(not b) a] [(< (length (memq a urgency)) (length (memq b urgency))) b] [else a]))

(define (folded-state states path folder?)
  (fold-left
    (lambda (found entry)
      (let ([reported (car entry)] [state (cdr entry)])
        (cond
          [(string=? reported path) (more-urgent found state)]
          [(and folder? (string=? reported (string-append path "/"))) (more-urgent found state)]
          [(and folder? (starts? reported (string-append path "/")) (not (eq? state 'ignored))) (more-urgent found state)]
          [(and (char=? #\/ (string-ref reported (- (string-length reported) 1))) (starts? path reported)) (more-urgent found state)]
          [else found])))
    #f states))

(define (paths-to depth)
  (if (= depth 0)
      '()
      (let ([below (paths-to (- depth 1))])
        (append '("a" "b" "ab")
                (apply append (map (lambda (name) (map (lambda (p) (string-append name "/" p)) below)) '("a" "b" "ab")))))))

(define all-paths (paths-to 4))

(define (random-element l) (list-ref l (random (length l))))

(define (random-states)
  (map (lambda (i)
         (let ([path (random-element all-paths)] [state (random-element urgency)])
           (cons (if (and (memq state '(untracked ignored)) (= 0 (random 2))) (string-append path "/") path) state)))
       (iota (random 8))))

(define plain (fresh! "plain"))

(define (states-of reported folder)
  (let ([report-these (lambda (original repository folder) reported)])
    (advice-add! git:file-states-under report-these)
    (let ([states (git:path-states plain folder)])
      (advice-remove! git:file-states-under report-these)
      states)))

(define (differences reported folder expected)
  (let ([states (states-of reported folder)])
    (filter values
      (apply append
        (map (lambda (path)
               (map (lambda (folder?)
                      (let ([want (expected path folder?)] [got (git:path-state states path folder?)])
                        (and (not (eq? want got)) (list reported path folder? want got))))
                    '(#t #f)))
             all-paths)))))

(test "git:path-state gives, for 400 random lists of states and every path of four names, what a walk over the list gives"
  (random-seed 7)
  (check-equal? '()
    (apply append
      (map (lambda (i)
             (let ([reported (random-states)])
               (differences reported "" (lambda (path folder?) (folded-state reported path folder?)))))
           (iota 400)))))

(test "of the states of one folder, a path outside it has none, whatever git reported"
  (random-seed 11)
  (check-equal? '()
    (apply append
      (map (lambda (i)
             (let ([reported (random-states)])
               (differences reported "a/b/"
                 (lambda (path folder?)
                   (and (or (string=? path "a/b") (starts? path "a/b/")) (folded-state reported path folder?))))))
           (iota 100))))
  (check-equal? #f (git:path-state (states-of '(("a/b/c" . modified)) "a/b") "" #t)))

(test "a folder takes the most urgent state below it, a conflict above all, and the root is a folder too; an ignored file colours none"
  (let ([all '(("f/1" . ignored) ("f/2" . untracked) ("f/3" . type-changed) ("f/4" . renamed) ("f/5" . added) ("f/6" . modified) ("f/7" . conflict))])
    (check-equal? '(#f untracked type-changed renamed added modified conflict)
      (map (lambda (n) (git:path-state (states-of (list-head all n) "") "f" #t)) '(1 2 3 4 5 6 7)))
    (let ([states (states-of (reverse all) "")])
      (check-equal? '(conflict conflict conflict #f)
        (list (git:path-state states "" #t) (git:path-state states "f" #t) (git:path-state states "f/" #t) (git:path-state states "f" #f))))))

(test "a folder git reports whole gives its state to every path under it, and an ignored one none to the folders above"
  (let ([repo (fresh! "whole")])
    (write! "whole/new/deep/a.txt" "a\n")
    (write! "whole/src/kept.txt" "k\n")
    (git! "whole" "add" "src")
    (git! "whole" "commit" "-qm" "src")
    (write! "whole/src/build/out.o" "o\n")
    (let ([states (git:path-states repo "")])
      (check-equal? '(untracked untracked untracked untracked)
        (map (lambda (p) (git:path-state states (car p) (cdr p))) '(("new" . #t) ("new/deep" . #t) ("new/deep/a.txt" . #f) ("new/unread" . #f))))
      (check-equal? '(ignored ignored #f #f)
        (map (lambda (p) (git:path-state states (car p) (cdr p)))
             '(("src/build" . #t) ("src/build/out.o" . #f) ("src" . #t) ("src/kept.txt" . #f)))))
    (let ([states (git:path-states repo "new/deep")])
      (check-equal? '(untracked untracked #f #f)
        (map (lambda (p) (git:path-state states (car p) (cdr p)))
             '(("new/deep" . #t) ("new/deep/a.txt" . #f) ("new" . #t) ("new/other" . #f)))))))

(test "each state git reports, on a real repository"
  (let ([repo (fresh! "kinds")] [lines "1\n2\n3\n4\n5\n6\n7\n8\n"])
    (for-each (lambda (n) (write! (string-append "kinds/" n) (string-append n "\n" lines))) '("d/changed" "e/old" "g/link" "h/gone"))
    (git! "kinds" "add" ".")
    (git! "kinds" "commit" "-qm" "files")
    (write! "kinds/d/changed" "other\n")
    (git! "kinds" "mv" "e/old" "e/new")
    (delete-file (git-test/repositories:path "kinds/g/link"))
    (git-test/repositories:run! "kinds" "ln" "-s" "nowhere" "g/link")
    (delete-file (git-test/repositories:path "kinds/h/gone"))
    (write! "kinds/i/added" "x\n")
    (git! "kinds" "add" "i/added")
    (let ([states (git:path-states repo "")])
      (check-equal? '((modified modified) (renamed renamed) (type-changed type-changed) (modified modified) (added added))
        (map (lambda (folder file) (list (git:path-state states folder #t) (git:path-state states (string-append folder "/" file) #f)))
             '("d" "e" "g" "h" "i") '("changed" "new" "link" "gone" "added")))
      (check-equal? #f (git:path-state states "e/old" #f))))
  (git-test/repositories:conflict! "conflicted")
  (check-equal? 'conflict (git:path-state (git:path-states (repository "conflicted") "") "f.txt" #f)))

(test "names with spaces, quotes, a line break and other letters keep their states, as files and as folders"
  (let ([repo (fresh! "names")] [names '("two words" "\"quoted\"" "it's" "first\nsecond" "caf\xe9; \x65e5;\x672c;" "back\\slash" "[a]*")])
    (for-each (lambda (n) (write! (string-append "names/" n "/" n) "x\n") (write! (string-append "names/whole " n "/f") "x\n")) names)
    (for-each (lambda (n) (git! "names" "add" (string-append "./" n "/" n))) '("two words" "\"quoted\"" "it's" "first\nsecond" "caf\xe9; \x65e5;\x672c;"))
    (git! "names" "--literal-pathspecs" "add" "back\\slash" "[a]*")
    (let ([states (git:path-states repo "")])
      (for-each
        (lambda (n)
          (check-equal? (list n 'added 'added 'untracked 'untracked)
            (list n (git:path-state states n #t) (git:path-state states (string-append n "/" n) #f)
                  (git:path-state states (string-append "whole " n) #t) (git:path-state states (string-append "whole " n "/f") #f))))
        names)
      (check-equal? 'added (git:path-state (git:path-states repo "first\nsecond") "first\nsecond/first\nsecond" #f)))))

(test "a repository inside the repository and a submodule have a state, and what they hold has none"
  (let ([repo (fresh! "outer")])
    (fresh! "module")
    (write! "module/m.txt" "m\n")
    (git! "module" "add" "m.txt")
    (git! "module" "commit" "-qm" "m")
    (git! "outer" "-c" "protocol.file.allow=always" "submodule" "--quiet" "add" "../module" "sub")
    (git! "outer" "commit" "-qm" "sub")
    (write! "outer/sub/m.txt" "changed\n")
    (fresh! "outer/inner")
    (write! "outer/inner/i.txt" "i\n")
    (fresh! "outer/build")
    (let ([states (git:path-states repo "")])
      (check-equal? '(modified #f #f)
        (map (lambda (p) (git:path-state states (car p) (cdr p))) '(("sub" . #t) ("sub/m.txt" . #f) ("sub/folder" . #t))))
      (check-equal? '(untracked #f #f)
        (map (lambda (p) (git:path-state states (car p) (cdr p))) '(("inner" . #t) ("inner/i.txt" . #f) ("inner/.gitignore" . #f))))
      (check-equal? '(ignored #f) (list (git:path-state states "build" #t) (git:path-state states "build/.gitignore" #f))))
    (check-equal? #f (git:path-state (git:path-states repo "inner") "inner/i.txt" #f))))

(test "a folder holding a .git that is no repository is a folder like any other"
  (let ([repo (fresh! "partial")])
    (write! "partial/part/a.txt" "a\n")
    (mkdir (git-test/repositories:path "partial/part/.git"))
    (check-equal? "partial" (git:repository-name (repository "partial/part")))
    (check-equal? '(untracked untracked)
      (list (git:path-state (git:path-states repo "") "part/a.txt" #f) (git:path-state (git:path-states repo "part/") "part/a.txt" #f)))))

(test "a folder that is gone has no states, and git's refusal raises"
  (check-equal? #f (git:path-state (git:path-states plain "gone") "gone/a" #f))
  (let ([broken (fresh! "broken")])
    (write! "broken/.git/HEAD" "nonsense\n")
    (check-raises git:failed-condition? (git:path-states broken ""))))

(test "git:path-states and git:path-state refuse other arguments"
  (check-raises assertion-violation? (git:path-states "plain" ""))
  (check-raises assertion-violation? (git:path-states plain #f))
  (check-raises assertion-violation? (git:path-state '() "a" #f))
  (check-raises assertion-violation? (git:path-state (git:path-states plain "") 'a #f)))
