#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (timers) (buffers) (files) (views) (layout) (layout-tabs) (layout-split) (sidebar)
        (command-picker) (dired) (ui) (git) (git-mode) (git-changes) (git-status-test) (git-test repositories) (git-changes-test))

(define edit! git-changes-test:edit!)
(define git! git-changes-test:git!)
(define write! git-changes-test:write!)
(define path git-changes-test:path)
(define go! git-changes-test:go!)
(define press! git-changes-test:press!)
(define groups git-changes-test:groups)
(define visit! git-changes-test:visit!)
(define settle! git-changes-test:settle!)
(define name git-changes-test:repository-name)

(define panel (git-changes-test:panel))

;; Every git process Tuna starts writes a line, and one whose arguments
;; hold what the file hold does waits while there is such a file.
(write! "counting-git"
  (let ([hold (path "hold")])
    (string-append "#!/bin/sh\necho \"$*\" >> " (path "calls") "\n"
                   "while [ -e " hold " ] && case \"$*\" in *\"$(cat " hold ")\"*) ;; *) false;; esac; do sleep 0.01; done\n"
                   "exec git \"$@\"\n")))
(git-test/repositories:run! "" "chmod" "+x" (path "counting-git"))
(options:set! git:program (path "counting-git"))

(define (forget-calls!) (write! "calls" "calls:\n"))
(define (call-lines) (git-status-test:read-file "calls"))

(define (reads-during thunk)
  (let ([before (git-changes-test:reads)])
    (thunk)
    (settle!)
    (- (git-changes-test:reads) before)))

(define (hold! arguments)
  (forget-calls!)
  (write! "hold" arguments))

(define (wait-until-held arguments)
  (test-runner:wait-until (lambda () (git-status-test:contains? (call-lines) arguments))))

(define (release!) (delete-file (path "hold")))

(for-each
  (lambda (repository)
    (git-changes-test:init! repository "a.txt" "b.txt")
    (edit! (string-append repository "/a.txt")))
  '("one" "two"))
(write! "outside/note.txt" "x\n")

;; git-branches reads the repository of each file visited for the status
;; line, and reports a repository it cannot read, as these tests make.
(let ([status (git:status (git:find-repository (path "two")))])
  (advice-add! git:status (lambda (next repository . listing) (if (null? listing) status (apply next repository listing)))))
(advice-add! git:file-states (lambda (next repository paths) (map (lambda (path) (cons path (git:file-state up-to-date))) paths)))

(define (listing) (dired:visit (path "two")))

(sidebar:add! "Source Control" 'source-control git-changes:buffer listing)
(timers:sleep 0)

(define user (layout:selected-view))

(define (toggle-panel!)
  (layout:select! user)
  (sidebar:toggle)
  (settle!))

(define (reports-of keys) (git-status-test:reports-during (lambda () (press! keys))))

(define changed '(("Changes" "a.txt")))

(define (rows) (map git-changes-test:label (ui:tree-rows panel)))

(define no-repository '("Not in a Git repository" "Initialize"))

(test "undrawn and with no count to show, the panel reads nothing; drawn outside any repository, it says so in one line, and acts on nothing"
  (options:set! git-changes:show-count? #f)
  (visit! "outside/note.txt")
  (check-equal? 0 (reads-during (lambda () (visit! "one/a.txt"))))
  (visit! "outside/note.txt")
  (git-changes-test:show!)
  (check-equal? no-repository (rows))
  (check-equal? '() (git-changes-test:title))
  (check-equal? '((git-changes:stage "No change at point")) (reports-of "s"))
  (check-equal? '((git-changes:stage-all "Not in a Git repository")) (reports-of "S")))

(test "with no repository, RET and the button make one in the user's folder"
  (for-each
    (lambda (make!)
      (git-changes-test:show!)
      (make!)
      (settle!)
      (check-equal? '("outside" (("Untracked" "note.txt"))) (list (name) (groups)))
      (buffers:kill! (git-status-test:status-buffer))
      (visit! "outside/note.txt")
      (git-test/repositories:run! "outside" "rm" "-rf" ".git")
      (git-changes-test:show!)
      (press! "g")
      (check-equal? no-repository (rows)))
    (list (lambda () (test-user:press! "RET"))
          (lambda ()
            (test-user:settle)
            (test-user:click-element! (car (test-user:elements (test-user:screen) "git-changes-initialize")))))))

(test "with no repository, it shows the first one made around the current file"
  (git:init (path "outside"))
  (settle!)
  (check-equal? '("outside" (("Untracked" "note.txt"))) (list (name) (groups)))
  (git-test/repositories:run! "outside" "rm" "-rf" ".git")
  (press! "g"))

(test "it follows the current file and a folder listing to their repository, and keeps its own for a file outside one or a buffer with no folder"
  (visit! "one/a.txt")
  (check-equal? '("one" (("Changes" "a.txt"))) (list (name) (groups)))
  (visit! "outside/note.txt")
  (check-equal? "one" (name))
  (visit! "two/a.txt")
  (check-equal? (list "two" changed) (list (name) (groups)))
  (let ([home (getenv "HOME")] [one (path "one")])
    (putenv "HOME" one)
    (layout:switch-to-buffer (buffers:make "*no folder*" ""))
    (settle!)
    (putenv "HOME" home))
  (check-equal? "two" (name))
  (layout:switch-to-buffer (dired:visit (path "one")))
  (settle!)
  (check-equal? "one" (name))
  (check-equal? (path "one/") (files:directory panel)))

(test "the header names the repository and its branch, or the commit of a detached HEAD"
  (visit! "one/a.txt")
  (check-equal? '("one" "main" "") (git-changes-test:title))
  (git-mode:run (git-changes-test:repository) '("checkout" "-q" "-b" "topic"))
  (settle!)
  (check-equal? '("one" "topic" "") (git-changes-test:title))
  (git-mode:run (git-changes-test:repository) '("checkout" "-q" "--detach"))
  (settle!)
  (check-equal? (list "one" (substring (git-status-test:git-out "one" "rev-parse" "HEAD") 0 7) "") (git-changes-test:title))
  (git-mode:run (git-changes-test:repository) '("checkout" "-q" "main"))
  (visit! "two/a.txt")
  (check-equal? '("two" "main" "") (git-changes-test:title)))

(test "it follows neither a prompt nor another panel nor itself"
  (visit! "one/a.txt")
  (layout:select! (find (lambda (v) (eq? (views:buffer v) (listing))) (layout:views)))
  (settle!)
  (check-equal? "one" (name))
  (test-user:press! "M-x")
  (check-equal? "one" (name))
  (press! "C-g")
  (git-changes-test:show!)
  (check-equal? "one" (name)))

(test "it moves to a repository made around the current file"
  (visit! "outside/note.txt")
  (check-equal? "one" (name))
  (git:init (path "outside"))
  (settle!)
  (check-equal? "outside" (name))
  (git-test/repositories:run! "outside" "rm" "-rf" ".git"))

(test "drawn first while a prompt is open, it shows the repository of the window the prompt came from"
  (visit! "two/a.txt")
  (check-equal? "two" (name))
  (toggle-panel!)
  (visit! "one/a.txt")
  (test-user:press! "M-x")
  (sidebar:toggle)
  (test-runner:wait-for-value "one" name)
  (test-user:press! "C-g")
  (settle!))

(test "a git command in a submodule shows in the repository around it"
  (git-changes-test:init! "module" "m.txt")
  (git-changes-test:init! "around" "a.txt")
  (git! "around" "-c" "protocol.file.allow=always" "submodule" "--quiet" "add" (path "module") "module")
  (git! "around" "commit" "-qm" "module")
  (visit! "around/a.txt")
  (check-equal? '(("No changes")) (groups))
  (write! "around/module/new.txt" "x\n")
  (git-mode:run (git:find-repository (path "around/module")) '("add" "new.txt"))
  (settle!)
  (check-equal? '(("Changes" "module")) (groups)))

(test "a repository's marks do not pass to another's file of the same path"
  (visit! "one/a.txt")
  (go! 'changes "a.txt")
  (press! "m")
  (visit! "two/a.txt")
  (check-equal? '() (git-changes-test:marked)))

(test "it refreshes after a save, a git command from anywhere and at g, keeping marks and what is open"
  (visit! "one/a.txt")
  (write! "one/loose.txt" "x\n")
  (git-changes-test:show!)
  (press! "g")
  (check-equal? '(("Changes" "a.txt") ("Untracked" "loose.txt")) (groups))
  (git-changes-test:mark! 'changes "a.txt")
  (go! 'untracked)
  (press! "RET")
  (visit! "one/b.txt")
  (test-user:type! "typed")
  (press! "C-x C-s")
  (check-equal? '(("Changes" "a.txt" "b.txt") ("Untracked")) (groups))
  (git-mode:run (git-changes-test:repository) '("add" "b.txt"))
  (settle!)
  (check-equal? '(("Staged" "b.txt") ("Changes" "a.txt") ("Untracked")) (groups))
  (check-equal? '((changes "a.txt")) (git-changes-test:marked)))

(test "undrawn again, it reads nothing after a save, a command or a change of file, and drawn again it reads once and is current"
  (toggle-panel!)
  (check-equal? 0
    (reads-during
      (lambda ()
        (test-user:type! "more")
        (press! "C-x C-s")
        (visit! "outside/note.txt")
        (visit! "one/a.txt")
        (git-mode:run (git:find-repository (path "one")) '("add" "a.txt")))))
  (check-equal? 1 (reads-during toggle-panel!))
  (check-equal? '(("Staged" "a.txt" "b.txt") ("Changes" "b.txt") ("Untracked")) (groups)))

(test "C-g while git reads the status leaves the panel as it was, and the read goes on"
  (git-changes-test:show!)
  (let ([before (groups)])
    (delete-file (path "one/loose.txt"))
    (hold! "status")
    (test-user:press! "g")
    (wait-until-held "status")
    (check-equal? '() (git-status-test:reports-during (lambda () (test-user:press! "C-g"))))
    (check-equal? before (groups))
    (test-user:press! "n")
    (check-equal? before (groups))
    (release!)
    (settle!)
    (check-equal? '(("Staged" "a.txt" "b.txt") ("Changes" "b.txt")) (groups))))

(test "a key typed while a git command from elsewhere runs acts on the rows it leaves"
  (for-each (lambda (f) (write! (string-append "one/" f) "x\n")) '("x.txt" "y.txt"))
  (press! "g")
  (ui:expand-tree-row! panel 'untracked)
  (go! 'untracked "x.txt")
  (hold! "add")
  (let ([repository (git-changes-test:repository)])
    (spawn-task (lambda (restore) (git-mode:run repository '("add" "x.txt")))))
  (wait-until-held "add")
  (test-user:press! "s")
  (release!)
  (settle!)
  (check-equal? '("Staged" "a.txt" "b.txt" "x.txt" "y.txt") (car (groups)))
  (git-mode:run (git-changes-test:repository) '("rm" "-qf" "x.txt" "y.txt"))
  (settle!))

(test "a git command that fails is told as Git's buffers tell it, once, and the panel keeps its rows"
  (write! "one/.git/index.lock" "")
  (go! 'changes "b.txt")
  (git-status-test:take-said!)
  (check-equal? '() (reports-of "s"))
  (let ([said (git-status-test:take-said!)])
    (check-equal? 1 (length said))
    (check (git-status-test:contains? (car said) "Git error: "))
    (check (git-status-test:contains? (car said) "[Type $ for details]")))
  (check-equal? '(("Staged" "a.txt" "b.txt") ("Changes" "b.txt")) (groups))
  (press! "$")
  (check (git-status-test:contains? (git-status-test:shown-buffer) "one"))
  (delete-file (path "one/.git/index.lock"))
  (visit! "one/a.txt"))

(test "a status git refuses is reported once, and the rows stay"
  (git-changes-test:show!)
  (git-test/repositories:run! "one" "cp" ".git/index" ".git/index.kept")
  (write! "one/.git/index" "broken")
  (check-equal? 1 (length (reports-of "g")))
  (check-equal? '(("Staged" "a.txt" "b.txt") ("Changes" "b.txt")) (groups))
  (git-test/repositories:run! "one" "mv" ".git/index.kept" ".git/index")
  (press! "g"))

(test "a repository deleted while git reads it leaves the panel empty, with no report, and no command acts on it"
  (go! 'staged "a.txt")
  (hold! "status")
  (test-user:press! "g")
  (wait-until-held "status")
  (check-equal? '()
    (git-status-test:reports-during
      (lambda ()
        (git-test/repositories:run! "" "rm" "-rf" "one")
        (release!)
        (settle!)
        (press! "g"))))
  (check-equal? no-repository (rows))
  (check-equal? '() (git-changes-test:title))
  (visit! "two/b.txt")
  (check-equal? (list "two" changed) (list (name) (groups))))

(test "a command on the rows of a repository deleted since says so and empties the panel"
  (git-changes-test:show!)
  (go! 'changes "a.txt")
  (git-test/repositories:run! "" "rm" "-rf" "two")
  (check-equal? (list (list 'git-changes:stage (string-append (path "two/") " is no longer a repository"))) (reports-of "s"))
  (check-equal? no-repository (rows)))
