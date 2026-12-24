#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (files) (views) (layout) (ui) (codicons) (material-icons) (python) (git) (git-changes) (git-status-test)
        (git-test repositories) (git-changes-test))

(define path git-changes-test:path)
(define write! git-changes-test:write!)
(define git! git-changes-test:git!)

(define visit! git-changes-test:visit!)

(git-changes-test:init! "kinds" "src/deep/modified.py" "gone.txt" "staged-gone.txt" "old/moves.txt" "link.txt" "half.txt")
(git-changes-test:edit! "kinds/src/deep/modified.py")
(delete-file (path "kinds/gone.txt"))
(git! "kinds" "rm" "-q" "staged-gone.txt")
(git-test/repositories:run! "kinds" "mkdir" "new")
(git! "kinds" "mv" "old/moves.txt" "new/moved.txt")
(git-test/repositories:run! "kinds" "ln" "-sf" "half.txt" "link.txt")
(git-changes-test:edit! "kinds/half.txt")
(git! "kinds" "add" "half.txt")
(git-changes-test:edit! "kinds/half.txt")
(write! "kinds/added.txt" "x\n")
(git! "kinds" "add" "added.txt")
(write! "kinds/loose.txt" "x\n")
(write! "kinds/folder/a.txt" "x\n")
(write! "kinds/folder/b.txt" "x\n")

(define (text e class) (let ([part (git-changes-test:part e class)]) (and part (test-user:element-text part))))

(define (titles e) (map (lambda (b) (test-user:element-attribute b "aria-label")) (test-user:elements e "ui-action")))

(define (parts group file)
  (let ([e (git-changes-test:row-element group file)])
    (list (test-user:element-attribute (car (test-user:elements-with (git-changes-test:part e "git-changes-file") "data-icon")) "data-icon")
          (text e "ui-tree-label") (text e "git-changes-folder") (text e "git-changes-letter")
          (test-user:element-attribute (git-changes-test:part e "git-changes-letter") "data-face")
          (titles e))))

(define (tooltip group file)
  (test-user:element-attribute (git-changes-test:part (git-changes-test:row-element group file) "git-changes-file") "title"))

(define on-changed '("Open file" "Discard changes" "Stage"))
(define on-staged '("Open file" "Unstage"))

(test "the panel lists each change in its group, a half-staged file in two, and no group that is empty"
  (visit! "kinds/half.txt")
  (git-changes-test:show!)
  (check-equal? '(("Staged" "added.txt" "half.txt" "staged-gone.txt" "moved.txt")
                  ("Changes" "gone.txt" "half.txt" "link.txt" "modified.py")
                  ("Untracked" "loose.txt" "a.txt" "b.txt"))
                (git-changes-test:groups))
  (check-equal? '(("4" ("Show changes" "Unstage")) ("4" ("Show changes" "Discard changes" "Stage")) ("3" ("Discard changes" "Stage")))
                (map (lambda (g) (let ([e (git-changes-test:row-element g)]) (list (text e "git-changes-count") (titles e)))) '(staged changes untracked))))

(test "a row is its icon, name, folder, the buttons of its group and its letter, which alone has the state's face"
  (check-equal?
    `(("plaintext" "added.txt" #f "A" "git-mode.added" ,on-staged)
      ("plaintext" "moved.txt" "new" "R" "git-mode.renamed" ,on-staged)
      ("plaintext" "staged-gone.txt" #f "D" "git-changes.deleted" ,on-staged)
      ("plaintext" "gone.txt" #f "D" "git-changes.deleted" ,on-changed)
      ("plaintext" "link.txt" #f "T" "git-mode.type-changed" ,on-changed)
      ("python" "modified.py" "src/deep" "M" "git-mode.modified" ,on-changed)
      ("plaintext" "a.txt" "folder" "U" "git-mode.untracked" ,on-changed))
    (map (lambda (place) (apply parts place))
         '((staged "added.txt") (staged "new/moved.txt") (staged "staged-gone.txt") (changes "gone.txt") (changes "link.txt")
           (changes "src/deep/modified.py") (untracked "folder/a.txt"))))
  (check-equal? '("git-mode.added")
                (map (lambda (e) (test-user:element-attribute e "data-face"))
                     (test-user:elements-with (git-changes-test:row-element 'staged "added.txt") "data-face"))))

(test "resting on a row tells its path, or both paths of a rename, and its state in words"
  (check-equal? '("old/moves.txt → new/moved.txt • Renamed, staged" "src/deep/modified.py • Modified" "gone.txt • Deleted" "link.txt • Type changed"
                  "loose.txt • Untracked")
                (map (lambda (place) (apply tooltip place))
                     '((staged "new/moved.txt") (changes "src/deep/modified.py") (changes "gone.txt") (changes "link.txt") (untracked "loose.txt")))))

(define (untracked) (cdr (assoc "Untracked" (git-changes-test:groups))))

(define (listed-with listing)
  (options:set! git-changes:untracked listing)
  (git-changes-test:settle!)
  (if (assoc "Untracked" (git-changes-test:groups)) (untracked) #f))

(test "untracked files of a folder of them are one by one, one row, or none, as the option or git's setting says"
  (check-equal? '("folder/" "loose.txt") (listed-with (git:untracked-listing normal)))
  (check-equal? (list "folder" "folder/" on-changed)
    (let ([e (git-changes-test:row-element 'untracked "folder/")])
      (list (test-user:element-attribute (car (test-user:elements-with (git-changes-test:part e "git-changes-file") "data-icon")) "data-icon")
            (text e "ui-tree-label") (titles e))))
  (check-equal? #f (listed-with (git:untracked-listing no)))
  (check-equal? '("folder/" "loose.txt") (listed-with #f))
  (git! "kinds" "config" "status.showUntrackedFiles" "all")
  (git-changes-test:show!)
  (git-changes-test:press! "g")
  (check-equal? '("loose.txt" "a.txt" "b.txt") (untracked))
  (check-equal? '("loose.txt" "a.txt" "b.txt") (listed-with (git:untracked-listing all))))

(test "S-TAB closes the groups and opens them again, 1 and 2 do each, and C-TAB closes the group at point"
  (define all (git-changes-test:groups))
  (define closed '(("Staged") ("Changes") ("Untracked")))
  (for-each
    (lambda (key expected)
      (git-changes-test:go! 'staged)
      (git-changes-test:press! key)
      (check-equal? expected (git-changes-test:groups)))
    '("S-TAB" "S-TAB" "1" "2" "C-TAB" "C-TAB")
    (list closed all closed all (cons '("Staged") (cdr all)) all)))

(test "a copy, where git's settings look for copies, is an added file that names its original"
  (git-changes-test:init! "copies" "a.txt")
  (git! "copies" "config" "status.renames" "copies")
  (write! "copies/copy.txt" (git-status-test:read-file "copies/a.txt"))
  (git-changes-test:edit! "copies/a.txt")
  (git! "copies" "add" ".")
  (visit! "copies/a.txt")
  (check-equal? `("plaintext" "copy.txt" #f "A" "git-mode.added" ,on-staged) (parts 'staged "copy.txt"))
  (check-equal? "a.txt → copy.txt • Added, staged" (tooltip 'staged "copy.txt")))

(test "a repository with no changes says so in one line, which no command acts on"
  (git-changes-test:init! "clean" "a.txt")
  (visit! "clean/a.txt")
  (check-equal? '(("No changes")) (git-changes-test:groups))
  (layout:select! (git-changes-test:view))
  (check-equal? '((git-changes:stage "No change at point") (git-changes:stage-all "Nothing to stage"))
    (append (git-status-test:reports-during (lambda () (git-changes-test:press! "s")))
            (git-status-test:reports-during (lambda () (git-changes-test:press! "S"))))))

(test "conflicted files are in Merge, above the others"
  (git-test/repositories:conflict! "conflict")
  (write! "conflict/loose.txt" "x\n")
  (visit! "conflict/loose.txt")
  (check-equal? '(("Merge" "f.txt") ("Untracked" "loose.txt")) (git-changes-test:groups))
  (check-equal? '("!" "git-mode.conflict" ("Open file" "Stage")) (cdddr (parts 'merge "f.txt")))
  (check-equal? '("1" ("Show changes" "Stage"))
                (let ([e (git-changes-test:row-element 'merge)]) (list (text e "git-changes-count") (titles e)))))

(test "names that are not ASCII, or hold spaces or a line break, are one row each, and stage, unstage and open"
  (define names '("a b.txt" "dir with space/ü.txt" "two\nlines.txt" "日本.txt"))
  (git-changes-test:init! "names")
  (for-each (lambda (name) (write! (string-append "names/" name) "x\n")) names)
  (visit! "names/a b.txt")
  (check-equal? '(("Untracked" "a b.txt" "two\\nlines.txt" "日本.txt" "ü.txt")) (git-changes-test:groups))
  (for-each (lambda (name) (git-changes-test:go! 'untracked name) (git-changes-test:press! "s"))
            names)
  (check-equal? '(("Staged" "a b.txt" "two\\nlines.txt" "日本.txt" "ü.txt")) (git-changes-test:groups))
  (check-equal? names
    (map (lambda (name)
           (git-changes-test:go! 'staged name)
           (git-changes-test:press! "o")
           (let ([opened (files:path (views:buffer (layout:selected-view)))] [root (path "names/")])
             (git-changes-test:show!)
             (substring opened (string-length root) (string-length opened))))
         names))
  (for-each (lambda (name) (git-changes-test:go! 'staged name) (git-changes-test:press! "u")) names)
  (check-equal? '(("Untracked" "a b.txt" "two\\nlines.txt" "日本.txt" "ü.txt")) (git-changes-test:groups)))

(if (git-test/repositories:any-bytes-names?)
    (test "names that are not UTF-8 are rows of their own, which stage; showing one and trashing one are refused by name"
      (git-changes-test:init! "raw")
      (git-test/repositories:write-escaped-file! "raw" "caf\\351.txt")
      (git-test/repositories:write-escaped-file! "raw" "caf\\350.txt")
      (visit! "raw/none.txt")
      (check-equal? '(("Untracked" "caf�.txt" "caf�.txt")) (git-changes-test:groups))
      (git-changes-test:go! 'untracked)
      (git-changes-test:press! "n")
      (check-equal? '((git-changes:show-diff "\"caf�.txt\" has a name that is not UTF-8"))
                    (git-status-test:reports-during (lambda () (git-changes-test:press! "RET"))))
      (check-equal? '((git-changes:discard "Cannot discard \"caf�.txt\": its name is not UTF-8"))
                    (git-status-test:reports-during (lambda () (git-changes-test:press! "k"))))
      (git-changes-test:press! "s")
      (check-equal? '(("Staged" "caf�.txt") ("Untracked" "caf�.txt")) (git-changes-test:groups)))
    (test-runner:skip-test "names that are not UTF-8" "this file system refuses them"))
