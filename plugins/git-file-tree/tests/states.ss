(import (tuna) (test) (test-runner) (test-user) (views) (layout) (buffers) (document) (dired) (git-dired) (file-tree) (file-tree-test) (git-file-tree)
        (git-file-tree-test) (git-test repositories) (files-test))

(define git! git-test/repositories:git!)
(define write! git-test/repositories:write-file!)
(define lettered git-file-tree-test:lettered)
(define wait-lettered git-file-tree-test:wait-lettered)

(git-test/repositories:conflict! "r")
(for-each (lambda (file) (write! (string-append "r/" file) (string-append file "\n1\n2\n3\n4\n5\n6\n")))
          '("changed.txt" "clean.txt" "old.txt" "staged.txt" "type" "src/deep/x.txt" "src/y.txt"))
(write! "r/.gitignore" "*.log\nbuild/\n")
(git! "r" "add" ".gitignore" "changed.txt" "clean.txt" "old.txt" "staged.txt" "type" "src")
(write! "r/f.txt" "ours\n")
(git! "r" "add" "f.txt")
(git! "r" "commit" "-qm" "files")
(git! "r" "checkout" "-q" "-b" "third" "HEAD~1")
(write! "r/f.txt" "third\n")
(git! "r" "commit" "-qam" "third")
(git! "r" "checkout" "-q" "main")
(git-test/repositories:run! "r" "sh" "-c" "git merge -q third >/dev/null; test $? = 1")
(write! "r/changed.txt" "other\n")
(write! "r/staged.txt" "other\n")
(git! "r" "add" "staged.txt")
(git! "r" "mv" "old.txt" "renamed.txt")
(write! "r/added.txt" "added\n")
(git! "r" "add" "added.txt")
(write! "r/untracked.txt" "untracked\n")
(write! "r/debug.log" "log\n")
(write! "r/build/out.o" "o\n")
(write! "r/new/deep/a.txt" "a\n")
(write! "r/src/deep/x.txt" "other\n")
(write! "r/src/new.txt" "new\n")
(write! "r/src/deep/x.log" "log\n")
(delete-file (git-test/repositories:path "r/type"))
(git-test/repositories:run! "r" "ln" "-s" "clean.txt" "type")

(define closed
  '("r !" "build I" "new U" "src M" ".gitignore" "added.txt A" "changed.txt M" "clean.txt" "debug.log I" "f.txt !" "renamed.txt R"
    "staged.txt M" "type T" "untracked.txt U"))

(define b
  (file-tree-test:plant! "States" '("~/r")
    (cons "~/r" (map (lambda (name) (string-append "~/r/" name))
                     '("build" "new" "src" ".gitignore" "added.txt" "changed.txt" "clean.txt" "debug.log" "f.txt" "renamed.txt" "staged.txt" "type"
                       "untracked.txt")))))

(define (toggle! path)
  (test-runner:wait-until (lambda () (member path (file-tree-test:shown b))))
  (file-tree-test:go! path)
  (file-tree-test:press! "TAB"))

(define (faces names marks)
  (filter values (map (lambda (name) (let ([m (assoc name marks)]) (and m (list name (caddr m))))) names)))

(define (letters names marks)
  (filter values (map (lambda (name) (let ([m (assoc name marks)]) (and m (list name (cadr m))))) names)))

(define (dired-marks)
  (define (listed element) (list (test-user:element-text element) (test-user:element-attribute element "data-git-dired-letter")
                                 (or (test-user:element-attribute element "data-face")
                                     (exists (lambda (e) (test-user:element-attribute e "data-face")) (test-user:elements-with element "data-face")))))
  (map listed (test-user:elements-with (test-user:screen) "data-git-dired-letter")))

(test "each state has its letter, a folder the most urgent below it though it is closed, and an ignored file none for the folder"
  (wait-lettered closed))

(test "a file shows its letter and a folder a dot; what is ignored shows neither"
  (check-equal? '(("r" "•") ("build" #f) ("new" "•") ("src" "•") (".gitignore" #f) ("added.txt" "A") ("changed.txt" "M") ("clean.txt" #f)
                  ("debug.log" #f) ("f.txt" "!") ("renamed.txt" "R") ("staged.txt" "M") ("type" "T") ("untracked.txt" "U"))
    (map (lambda (m) (list (car m) (cadr m))) (git-file-tree-test:marks))))

(test "the letter has the name's face, and the tooltip says the state"
  (for-each (lambda (m) (check-equal? (list (car m) (caddr m)) (list (car m) (cadddr m)))) (filter cadr (git-file-tree-test:marks)))
  (check-equal? '("~/r • conflicted" "~/r/build • ignored" "~/r/new • untracked" "~/r/src • modified" "~/r/.gitignore" "~/r/added.txt • added"
                  "~/r/changed.txt • modified" "~/r/clean.txt" "~/r/debug.log • ignored" "~/r/f.txt • conflicted" "~/r/renamed.txt • renamed"
                  "~/r/staged.txt • modified" "~/r/type → clean.txt • type changed" "~/r/untracked.txt • untracked")
    (map (lambda (m) (list-ref m 4)) (git-file-tree-test:marks))))

(test "an open folder keeps its state, and what is in it shows its own"
  (for-each toggle! '("~/r/src" "~/r/src/deep"))
  (wait-lettered
    '("r !" "build I" "new U" "src M" "deep M" "x.log I" "x.txt M" "new.txt U" "y.txt" ".gitignore" "added.txt A" "changed.txt M" "clean.txt"
      "debug.log I" "f.txt !" "renamed.txt R" "staged.txt M" "type T" "untracked.txt U")))

(test "what is in a folder git reports whole has the folder's state"
  (for-each toggle! '("~/r/src" "~/r/build" "~/r/new" "~/r/new/deep"))
  (test-runner:wait-for-value '("r !" "build I" "out.o I" "new U" "deep U" "a.txt U" "src M") (lambda () (list-head (lettered) 7))))

(test "names have the faces they have in a listing of the folder, and files the letters"
  (let ([files '("added.txt" "changed.txt" "f.txt" "renamed.txt" "staged.txt" "untracked.txt")] [names '("build" "new" "src" "added.txt" "changed.txt" "debug.log" "f.txt" "renamed.txt" "staged.txt" "untracked.txt")]
        [tree (git-file-tree-test:marks)])
    (views:set-buffer! (layout:selected-view) (dired:visit (files-test:expand "~/r")))
    (test-runner:wait-for-value (faces names tree) (lambda () (test-user:settle) (faces names (dired-marks))))
    (check-equal? (letters files tree) (letters files (dired-marks)))
    (check-equal? 10 (length (faces names tree)))))
