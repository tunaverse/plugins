#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (files) (dired) (modes) (views) (layout) (layout-split) (sidebar) (ui) (hooks) (completion)
        (git) (git-mode) (git-diff) (git-changes) (git-status-test) (git-test repositories) (transient-test) (git-changes-test))

(define write! git-changes-test:write!)
(define edit! git-changes-test:edit!)
(define git! git-changes-test:git!)
(define go! git-changes-test:go!)
(define press! git-changes-test:press!)
(define click! git-changes-test:click!)
(define opened git-changes-test:opened)
(define path git-changes-test:path)

(define panel (git-changes-test:panel))

(git-changes-test:init! "repo" "half.txt" "old.txt" "gone.txt" "other.txt" "deep/in.txt")
(write! "repo/half.txt" "staged\n")
(git! "repo" "add" "half.txt")
(write! "repo/half.txt" "staged\nworktree\n")
(git! "repo" "mv" "old.txt" "new.txt")
(delete-file (path "repo/gone.txt"))
(edit! "repo/deep/in.txt")
(edit! "repo/other.txt")
(write! "repo/loose.txt" "x\n")
(write! "repo/folder/a.txt" "x\n")

(sidebar:add! "Source Control" 'source-control git-changes:buffer)
(git-changes-test:visit! "repo/other.txt")
(git-changes-test:show!)

(define (diff) (document:text (buffers:document (views:buffer (git-changes-test:users-view)))))

(define (shown? . parts) (for-all (lambda (part) (git-status-test:contains? (diff) part)) parts))

(define (panel-selected?) (eq? panel (views:buffer (layout:selected-view))))

(define (reports-of keys) (git-status-test:reports-during (lambda () (press! keys))))

(test "show opens the panel in the sidebar and selects it"
  (check-equal? '(#t "Source Control") (list (panel-selected?) (layout:part-title (layout:view-node (layout:selected-view))))))

(test "RET shows the changes of the file's own side in the user's view, and the panel stays selected"
  (go! 'staged "half.txt")
  (press! "RET")
  (check-equal? "*git-diff: repo*" (opened))
  (check-equal? "Staged changes in file half.txt" (git-diff:description (git-diff:buffer-spec (views:buffer (git-changes-test:users-view)))))
  (check (shown? "+staged"))
  (check (not (shown? "+worktree")))
  (go! 'changes "half.txt")
  (press! "RET")
  (check (shown? "+worktree"))
  (check (not (shown? "+staged")))
  (check (not (shown? "other.txt")))
  (check (panel-selected?)))

(test "a click does the same, on a name, a folder or a letter"
  (for-each
    (lambda (class)
      (go! 'staged "half.txt")
      (press! "RET")
      (test-user:click-element! (git-changes-test:part (git-changes-test:row-element 'changes "deep/in.txt") class))
      (git-changes-test:settle!)
      (check (shown? "+edited" "deep/in.txt"))
      (check-equal? '(#t (changes "deep/in.txt")) (list (panel-selected?) (git-changes-test:at))))
    '("ui-tree-label" "git-changes-folder" "git-changes-letter" "ui-tree-row-content")))

(test "a renamed file's diff is of both its names, and a deleted file's shows what went"
  (click! 'staged "new.txt")
  (check (shown? "old.txt" "new.txt"))
  (check (not (shown? "+1")))
  (click! 'changes "gone.txt")
  (check (shown? "-gone.txt" "-9")))

(test "an untracked file opens, an untracked folder as a listing, and the panel stays selected"
  (click! 'untracked "loose.txt")
  (check-equal? (list (path "repo/loose.txt") #t) (list (opened) (panel-selected?)))
  (options:set! git-changes:untracked (git:untracked-listing normal))
  (git-changes-test:settle!)
  (click! 'untracked "folder/")
  (options:unset! git-changes:untracked)
  (check-equal? dired:mode (modes:major-mode (views:buffer (git-changes-test:users-view)))))

(test "o opens the file of any row and selects it; a deleted one is refused by name"
  (go! 'staged "half.txt")
  (press! "o")
  (check-equal? (list (path "repo/half.txt") #f) (list (opened) (panel-selected?)))
  (go! 'changes "gone.txt")
  (check-equal? '((git-changes:find-file "\"gone.txt\" is not in the working tree")) (reports-of "o")))

(define (closed? group)
  (null? (filter (lambda (row) (and (pair? (ui:tree-row-key row)) (eq? group (car (ui:tree-row-key row))))) (ui:tree-rows panel))))

(define (described) (git-diff:description (git-diff:buffer-spec (views:buffer (git-changes-test:users-view)))))

(test "RET on a group and its button show its changes in one diff, and the group stays open"
  (go! 'staged)
  (press! "RET")
  (check-equal? '("Staged changes" #f #t) (list (described) (closed? 'staged) (panel-selected?)))
  (check (shown? "+staged" "new.txt"))
  (git-changes-test:click-group-button! 'changes "Show changes")
  (check-equal? '("Unstaged changes" #f) (list (described) (closed? 'changes)))
  (check (shown? "+worktree" "-gone.txt" "other.txt"))
  (check (not (shown? "new.txt"))))

(test "TAB and a click on a group close and open it, and so does RET on the group of untracked files, which have no diff"
  (for-each
    (lambda (group act!)
      (go! group)
      (act!)
      (check (closed? group))
      (act!)
      (check (not (closed? group))))
    '(staged staged untracked)
    (list (lambda () (press! "TAB"))
          (lambda ()
            (test-user:click-element! (git-changes-test:row-element 'staged))
            (git-changes-test:settle!))
          (lambda () (press! "RET")))))

(test "a conflicted file opens"
  (git-test/repositories:conflict! "conflict")
  (git-changes-test:visit! "conflict/g.txt")
  (click! 'merge "f.txt")
  (check-equal? (path "conflict/f.txt") (opened)))

(test "beside conflicts, the diff of Changes leaves them out, and the diff of Merge has them alone"
  (write! "conflict/g.txt" "x\n")
  (git! "conflict" "add" "g.txt")
  (edit! "conflict/g.txt")
  (press! "g")
  (go! 'changes)
  (press! "RET")
  (check (shown? "g.txt"))
  (check (not (shown? "f.txt")))
  (go! 'merge)
  (press! "RET")
  (check (shown? "f.txt"))
  (check (not (shown? "g.txt"))))

(test "c shows the commit menu, and commits in the panel's repository, whatever repository the last view is in"
  (git-changes-test:visit! "repo/other.txt")
  (git-changes-test:init! "elsewhere" "a.txt")
  (go! 'staged)
  (let ([user (git-changes-test:users-view)])
    (git-status-test:press! "c")
    (check-equal? "Commit" (car (transient-test:menu)))
    (views:set-buffer! user (files:visit (path "elsewhere/a.txt")))
    (test-user:press! "c")
    (git-status-test:wait-until-shown "COMMIT_EDITMSG")
    (check-equal? (path "repo/.git/COMMIT_EDITMSG") (files:path (views:buffer (layout:selected-view))))
    (test-user:type! "From the panel")
    (test-user:press! "C-c C-c")
    (git-changes-test:settle!)
    (test-runner:wait-for-value "From the panel\n" (lambda () (git-status-test:git-out "repo" "log" "-1" "--format=%s")))))

(define (file-target)
  (let ([target (buffers:with-buffer panel
                  (exists (lambda (find-target) (find-target (git-changes-test:view))) (hooks:entries completion:target-finders)))])
    (and target (eq? completion:file-category (completion:target-category target)) (completion:target-value target))))

(test "the first target at point is the row's file, whatever words its name has, and a group's row has none"
  (write! "repo/two words.txt" "x\n")
  (git-changes-test:visit! "repo/other.txt")
  (go! 'untracked "two words.txt")
  (check-equal? (path "repo/two words.txt") (file-target))
  (go! 'untracked)
  (check-equal? #f (file-target)))
