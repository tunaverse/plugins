#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (commands) (processes) (buffers) (document) (views) (layout) (files) (files-test) (save-place) (persist-text-scale)
        (undo-log) (projects) (scratch) (dired) (ui) (file-tree) (file-tree-test) (terminal) (terminal-test) (pi client) (pi-test) (acp client) (acp-test)
        (agents) (agents-test) (sidebar) (git-commit) (git-changes) (git-changes-test) (git-test repositories))

(define home (getenv "HOME"))
(define outside (string-append (path-parent home) "/outside"))

(define (visit! path) (let ([b (files:visit (files-test:expand path))]) (layout:switch-to-buffer b) b))

(file-tree-test:make! "~/work/app/src/deep.txt" "~/work/app/open.txt" "~/work/app/left.txt" "~/work/app/~x/odd name.txt" "~/listed/a.txt")
(files-test:write-text! "~/work/app/left.txt" "one\ntwo\nthree\n")
(unless (file-exists? outside) (mkdir outside))
(files-test:write-text! (string-append outside "/far.txt") "far\naway\n")

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer))
(git-changes-test:init! "repo" "a.txt")
(git-changes-test:edit! "repo/a.txt")
(git-changes-test:git! "repo" "add" "a.txt")
(git-changes-test:visit! "repo/a.txt")
(git-changes-test:show!)
(git-changes-test:go-to-box!)
(test-user:type! "Half")
(git-test/repositories:run! "" "sh" "-c" "cp -r repo dated; cd dated; GIT_COMMITTER_DATE='@1700000000 +0000' git commit -q --amend --allow-empty --no-edit")
(git-changes-test:visit! "dated/a.txt")
(git-changes-test:show!)
(options:set! git-commit:reword-override-date? #f)
(git-changes-test:press! "c w")
(test-user:type! ", dated")

(define user (git-changes-test:users-view))
(layout:select! user)

(for-each
  (lambda (path)
    (let* ([b (files:visit (files-test:expand path))] [v (views:make b)])
      (views:set-point! v 5)
      (views:drop! v)
      (buffers:kill! b)))
  (list "~/work/app/left.txt" (string-append outside "/far.txt")))

(visit! "~/work/app/~x/odd name.txt")
(views:with-view (layout:selected-view) (commands:run views:text-scale-increase 2))

(buffers:replace! (visit! "~/work/app/open.txt") 1 1 "unsaved ")

(git-test/repositories:git! "" "init" "-q" "work/app")
(projects:remember! (projects:find (files-test:expand "~/work/app/")))
(dired:visit (files-test:expand "~/listed"))

(buffers:replace! (scratch:make "*notes*") 1 1 "jotted")

(file-tree:pin-folder (files-test:expand "~/work/app") "The app")
(define tree (file-tree:buffer))
(views:set-buffer! user tree)
(test-runner:wait-until (lambda () (member (files-test:expand "~/work/app/src") (file-tree-test:rows tree))))
(ui:expand-tree-row! tree (files-test:expand "~/work/app/src"))
(test-runner:wait-until (lambda () (member (files-test:expand "~/work/app/src/deep.txt") (file-tree-test:rows tree))))

(define t (terminal:start #f (processes:options [directory (files-test:expand "~/work/app")])))
(terminal-test:wait-for t "$ ")
(pi-test:started (files-test:expand "~/work/app") "kept-session")
(acp-test:turn! (acp-test:started (files-test:expand "~/work/app")) "(say \"m1\" \"Kept\")")
(agents-test:tell! "gone" (agents:facts [title "Gone"] [program "Fake"] [folder (files-test:expand "~/work/app/src")] [started agents-test:started]
                            [activity (agents:activity working)]
                            [subagents (list (cons "below" (agents:facts [title "Below"] [program "Fake"] [folder (files-test:expand "~/work/app/~x")]
                                                             [activity (agents:activity idle)] [turn (agents-test:finished)])))]))
(agents:gone! agents-test:source "gone" (agents-test:failed "ended"))
(test-user:settle)

(test "before the move"
  (check-equal? '("Gone") (map agents:title (agents:all))))
