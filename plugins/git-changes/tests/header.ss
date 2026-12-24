#!tuna
(import (tuna) (test) (test-user) (options) (kill-ring) (views) (layout) (sidebar) (outline-list) (git) (git-mode) (git-changes) (git-status-test) (git-test repositories)
        (transient-test) (git-changes-test))

(define git! git-changes-test:git!)
(define title git-changes-test:title)
(define commit! git-changes-test:commit!)

(sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed outline-list:buffer))

(define (header) (car (test-user:elements (test-user:screen) "split-header")))

(define (tooltip) (test-user:element-attribute (git-changes-test:part (header) "git-changes-title") "title"))

(define (buttons) (map (lambda (b) (test-user:element-attribute b "title")) (test-user:elements (header) "ui-action")))

(define (click-button! title)
  (test-user:click-element! (find (lambda (b) (string=? title (test-user:element-attribute b "title"))) (test-user:elements (header) "ui-action")))
  (git-changes-test:settle!))

(define (refreshed-title)
  (git-changes-test:show!)
  (git-changes-test:press! "g")
  (title))

;; Another clone commits what the repository is then behind of.
(define (commit-elsewhere! name)
  (git! "" "clone" "-q" (git-changes-test:path (string-append name ".git")) "elsewhere")
  (commit! "elsewhere" "b.txt")
  (git! "elsewhere" "push" "-q")
  (git! name "fetch" "-q"))

(git-changes-test:init-with-remote! "shop" "a.txt" "b.txt")
(git-changes-test:visit! "shop/a.txt")
(git-changes-test:show!)

(test "the header names the repository and the branch, and how many commits it is ahead of its remote, behind it, or both"
  (check-equal? '("shop" "main" "") (title))
  (commit! "shop" "a.txt")
  (commit! "shop" "a.txt")
  (check-equal? '("shop" "main" "↑2") (refreshed-title))
  (check (git-status-test:contains? (tooltip) "shop/ • main is 2 commits ahead of origin/main"))
  (commit-elsewhere! "shop")
  (check-equal? '("shop" "main" "↑2 ↓1") (refreshed-title))
  (check (git-status-test:contains? (tooltip) "main is 2 commits ahead of origin/main and 1 commit behind"))
  (git! "shop" "reset" "-q" "--hard" "HEAD~2")
  (check-equal? '("shop" "main" "↓1") (refreshed-title))
  (check (git-status-test:contains? (tooltip) "main is 1 commit behind origin/main")))

(test "without a remote branch it counts nothing, and with no branch it names the commit"
  (git! "shop" "checkout" "-q" "--no-track" "-b" "topic")
  (check-equal? '("shop" "topic" "") (refreshed-title))
  (check (git-status-test:contains? (tooltip) "topic has no remote branch"))
  (git! "shop" "checkout" "-q" "--detach")
  (let ([commit (substring (git-status-test:git-out "shop" "rev-parse" "HEAD") 0 7)])
    (check-equal? (list "shop" commit "") (refreshed-title))
    (check (git-status-test:contains? (tooltip) (string-append "No branch is checked out, but the commit " commit))))
  (git! "shop" "checkout" "-q" "main"))

(test "a repository without a commit has its branch"
  (git! "" "init" "-q" "-b" "main" "new")
  (git-changes-test:write! "new/a.txt" "x\n")
  (git-changes-test:visit! "new/a.txt")
  (check-equal? '("new" "main" "") (title)))

;; A branch and main that both change the line of f.txt.
(define (diverged! name)
  (git! "" "init" "-q" "-b" "main" name)
  (for-each
    (lambda (branch text)
      (unless (string=? branch "main") (git! name "checkout" "-q" "-b" branch "main~0"))
      (git-changes-test:write! (string-append name "/f.txt") text)
      (git! name "add" ".")
      (git! name "commit" "-qm" text))
    '("main" "topic") '("base" "topic"))
  (git! name "checkout" "-q" "main")
  (git-changes-test:write! (string-append name "/f.txt") "main")
  (git! name "commit" "-qam" "main"))

(define (operation name . arguments)
  (git-test/repositories:run! name "sh" "-c" (string-append "git " (fold-right (lambda (a acc) (string-append a " " acc)) "" arguments) "|| true"))
  (list-tail (refreshed-title) 3))

(test "a merge, rebase, cherry-pick or revert under way stands beside the branch until it ends"
  (diverged! "stopped")
  (git-changes-test:visit! "stopped/f.txt")
  (check-equal? '("merging") (operation "stopped" "merge" "topic"))
  (check-equal? '() (operation "stopped" "merge" "--abort"))
  (check-equal? '("rebasing") (operation "stopped" "rebase" "topic"))
  (check-equal? '() (operation "stopped" "rebase" "--abort"))
  (check-equal? '("cherry-picking") (operation "stopped" "cherry-pick" "topic"))
  (check-equal? '() (operation "stopped" "cherry-pick" "--abort"))
  (check-equal? '("reverting") (operation "stopped" "revert" "--no-edit" "HEAD~1"))
  (check-equal? '() (operation "stopped" "revert" "--abort")))

(test "its buttons name their keys, show the tree and the list, and read the repository again, whatever view is selected"
  (git-changes-test:visit! "shop/a.txt")
  (check-equal? '("Show as a tree  v" "Refresh  g" "Git commands  ?") (buttons))
  (git-changes-test:edit! "shop/a.txt")
  (let ([user (layout:selected-view)])
    (click-button! "Refresh  g")
    (check-equal? '("Changes" "  a.txt") (git-changes-test:outline))
    (click-button! "Show as a tree  v")
    (check-equal? '("Show as a list  v" "Refresh  g" "Git commands  ?") (buttons))
    (click-button! "Show as a list  v")
    (check-equal? '("Show as a tree  v" "Refresh  g" "Git commands  ?") (buttons))
    (check (eq? user (layout:selected-view)))))

(define (menu-of keys-or-title)
  (git-changes-test:show!)
  (if (string=? keys-or-title "Git commands  ?") (click-button! keys-or-title) (git-changes-test:press! keys-or-title))
  (let ([shown (transient-test:menu)])
    (test-user:press! "C-g")
    (git-changes-test:settle!)
    shown))

(test "? and the header's button show the panel's menu"
  (let ([expected '("Source control"
                    ("Remote" ("f" "Fetch") ("F" "Pull") ("P" "Push"))
                    ("Repository" ("c" "Commit") ("b" "Branch") ("m" "Merge") ("r" "Rebase") ("z" "Stash") ("t" "Tag") ("l" "Log"))
                    ("Changes" ("S" "Stage all") ("U" "Unstage all") ("v" "Show as a tree") ("o" "Sort (by path)"))
                    ("More" ("?" "Every Git menu") ("$" "Git's output")))])
    (check-equal? expected (menu-of "?"))
    (check-equal? expected (menu-of "Git commands  ?"))))

(test "the panel's own keys show Git's menus, as every Git buffer's do, except those the panel and the tree have"
  (check-equal? '("Fetch" "Pull" "Push" "Branch" "Log" "Stash" "Rebase" "Commit" "Transient and dwim commands")
                (map (lambda (key) (car (menu-of key)))
                     '("f" "F" "P" "b" "l" "z" "r" "c" "h")))
  (git-changes-test:go! 'changes "a.txt")
  (git-changes-test:press! "m")
  (check-equal? '((changes "a.txt")) (git-changes-test:marked))
  (git-changes-test:press! "t")
  (check-equal? #f (memq 'changes (map (lambda (m) (and (pair? m) (car m))) (git-changes-test:marked))))
  (check-equal? '((git-changes:unstage-all "Nothing to unstage")) (git-status-test:reports-during (lambda () (git-changes-test:press! "U")))))

(test "an entry chosen in the menu acts on the panel's repository while a file of another is selected"
  (git-changes-test:init! "other" "o.txt")
  (git-changes-test:edit! "other/o.txt")
  (git-changes-test:visit! "shop/a.txt")
  (let ([user (layout:selected-view)])
    (click-button! "Git commands  ?")
    (transient-test:click-entry! "S")
    (git-changes-test:settle!)
    (check (eq? user (layout:selected-view)))
    (check-equal? '("M  a.txt\n" " M o.txt\n") (list (git-changes-test:short "shop") (git-changes-test:short "other")))
    (click-button! "Git commands  ?")
    (test-user:press! "b")
    (test-user:settle)
    (check-equal? "Branch" (car (transient-test:menu)))
    (test-user:press! "C-g")
    (git-changes-test:settle!)))

(define (click-header!)
  (test-user:click-element! (car (test-user:elements (header) "split-header-button")))
  (git-changes-test:settle!))

(test "a closed section's header has no buttons, and names a repository only while one is read for it"
  (click-header!)
  (check-equal? '(() "other") (begin (git-changes-test:visit! "other/o.txt") (list (buttons) (car (title)))))
  (options:set! git-changes:show-count? #f)
  (git-changes-test:settle!)
  (check-equal? '("Source Control" ()) (list (test-user:element-text (car (test-user:elements (header) "split-header-title"))) (title)))
  (git-changes-test:visit! "shop/a.txt")
  (click-header!)
  (check-equal? '("shop" 3) (list (car (title)) (length (buttons))))
  (options:unset! git-changes:show-count?)
  (git-changes-test:settle!))

(test "M-w copies the text of the region, as in any buffer"
  (git-changes-test:show!)
  (git-changes-test:go! 'staged)
  (git-changes-test:press! "C-SPC C-e M-w")
  (check-equal? "Staged" (kill-ring:text (kill-ring:current))))
