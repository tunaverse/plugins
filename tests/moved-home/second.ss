#!tuna
(import (tuna) (test) (test-runner) (test-user) (commands) (buffers) (document) (views) (layout) (files) (files-test) (save-place) (persist-text-scale)
        (undo) (undo-log) (projects) (scratch) (dired) (file-tree) (file-tree-test) (terminal) (terminal-test) (pi client) (pi-test) (acp client) (acp-test)
        (agents) (agents-test) (sidebar) (git-commit) (git-changes) (git-changes-test) (git-test repositories))

(define expand files-test:expand)
(define far (string-append (path-parent (getenv "HOME")) "/outside/far.txt"))

(define (text b) (document:text (buffers:document b)))

(test "open files come back, one with its unsaved edits and their undo history"
  (test-runner:wait-until (lambda () (files:buffer-visiting (expand "~/work/app/open.txt"))))
  (let ([open (files:buffer-visiting (expand "~/work/app/open.txt"))])
    (check (files:buffer-visiting (expand "~/work/app/~x/odd name.txt")))
    (check-equal? '("unsaved open.txt\n" #t) (list (text open) (buffers:modified? open)))
    (layout:switch-to-buffer open)
    (views:with-view (layout:selected-view) (commands:run undo:undo))
    (check-equal? '("open.txt\n" #f) (list (text open) (buffers:modified? open)))))

(test "recent files, places and text scales are of the files where they are"
  (for-each (lambda (path) (check (member path (files:recent-files))))
    (list (expand "~/work/app/left.txt") (expand "~/work/app/~x/odd name.txt") far))
  (check-equal? '(5 5) (map (lambda (path) (views:last-point (files:visit path))) (list (expand "~/work/app/left.txt") far)))
  (check-equal? 2 (cdr (assoc (list 'file (expand "~/work/app/~x/odd name.txt")) (persist-text-scale:scales)))))

(test "known projects, listings and scratch buffers come back"
  (check (member (expand "~/work/app/") (projects:known-roots)))
  (test-runner:wait-until (lambda () (member (expand "~/listed/") (map dired:folder (filter dired:folder (buffers:all))))))
  (check-equal? "jotted" (let ([s (text (buffers:find "*notes*"))]) (substring s 0 (min 6 (string-length s))))))

(test "a file tree shows its pinned folder and the folders open in it"
  (check-equal? (list (cons "The app" (expand "~/work/app"))) (file-tree:pinned-folders))
  (views:set-buffer! (layout:selected-view) (file-tree:buffer))
  (test-runner:wait-until (lambda () (member (expand "~/work/app/src/deep.txt") (file-tree-test:rows (file-tree:buffer))))))

(test "a terminal's shell starts in its folder"
  (let ([t (terminal-test:running "*terminal*")])
    (check-equal? (expand "~/work/app") (terminal:directory t))
    (terminal:send! t "echo \"in ${PWD##*/after/}\"\r")
    (terminal-test:wait-for t "in work/app")))

(test "chats and agents are in their folders"
  (check-equal? (list (expand "~/work/app")) (map pi/client:chat-directory (pi/client:chats)))
  (pi-test:idle (car (pi/client:chats)))
  (check-equal? (list (expand "~/work/app")) (map acp/client:session-directory (acp/client:sessions)))
  (acp-test:idle (car (acp/client:sessions)))
  (let ([gone (find (lambda (a) (equal? "Gone" (agents:title a))) (agents:all))])
    (check-equal? (list (expand "~/work/app/src/") (expand "~/work/app/")) (list (agents:folder gone) (agents:project gone)))
    (check-equal? (list (expand "~/work/app/~x/")) (map agents:folder (agents:children gone)))))

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer))

(define (visit-repository! name)
  (git-changes-test:visit! (string-append name "/a.txt"))
  (git-changes-test:show!)
  (git-changes-test:go-to-box!))

(test "a repository has its draft, and a message begun its committer date"
  (visit-repository! "repo")
  (check-equal? "Half" (git-changes-test:box-text))
  (visit-repository! "dated")
  (check-equal? "base, dated" (git-changes-test:box-text))
  (git-changes-test:press! "C-c C-c")
  (check-equal? '("base, dated 1700000000") (git-changes-test:log-lines "dated" "-1" "--format=%s %ct")))
