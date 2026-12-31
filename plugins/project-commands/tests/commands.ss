#!tuna
(import (tuna) (test) (test-runner) (test-user) (ask) (options) (keys) (commands) (web) (buffers) (document) (views) (layout) (files)
        (completion) (completion-list) (file-picker) (buffer-picker) (command-picker) (dired) (runs) (shell-commands)
        (projects) (jobs) (project-commands) (completion-test sessions) (completion-test picking) (shell-commands-test) (projects-test trees))

(define (remove-duplicates xs) (fold-right (lambda (x kept) (if (member x kept) kept (cons x kept))) '() xs))

(projects-test/trees:make!)

(define path projects-test/trees:path)

(define (view) (layout:selected-view))

(define (shown) (views:buffer (view)))

(define (shown-path) (files:path (shown)))

(define (question)
  (let ([shown (test-user:elements (test-user:screen) "minibuffer-question")])
    (and (pair? shown) (test-user:element-text (car shown)))))

(define (visit! name) (layout:switch-to-buffer (files:visit (path name))))

(test "C-x p is project-commands:keymap, whose keys run the project commands"
  (for-each
    (lambda (key command) (check (eq? command (keys:lookup (test-user:client) (string-append "C-x p " key)))))
    '("f" "b" "k" "c" "!" "&" "x" "d" "D" "r")
    (list project-commands:find-file project-commands:switch-to-buffer project-commands:kill-buffers project-commands:compile
          project-commands:shell-command project-commands:async-shell-command project-commands:execute-extended-command
          project-commands:find-folder project-commands:visit-root project-commands:query-replace-regexp))
  (check (eq? project-commands:keymap (keys:lookup (test-user:client) "C-x p"))))

(test "C-x p f reads a file of the project by its path from the root, and visits it in the selected view"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p f")
  (check-equal? "Find file in ~/src/app/: " (question))
  (check-equal? (list completion:relative-file-category) (completion:session-categories (completion-test/picking:session)))
  (check (member "libs/lib/vendor/inner/inner.ss" (completion-test/picking:choices)))
  (test-user:type! "deep/b")
  (check-equal? '("lib/deep/b.ss") (completion-test/picking:choices))
  (completion-test/picking:press-until-ended! "RET" project-commands:find-file)
  (check-equal? (path "src/app/lib/deep/b.ss") (shown-path)))

(test "keys typed at once after C-x p f reach its prompt while the project is found"
  (visit! "src/app/lib/a.ss")
  (projects-test/trees:finding-slowly
    (lambda ()
      (test-user:press-together! "C-x p f d e e p / b")
      (test-runner:wait-until completion-test/picking:session)
      (test-runner:wait-for-value '("lib/deep/b.ss") completion-test/picking:choices)))
  (check-equal? '() (completion-test/picking:quit!))
  (check (not (buffers:modified? (shown)))))

(test "C-g while the project is found drops the keys typed for the prompt, and a key after it acts in the file"
  (visit! "src/app/lib/a.ss")
  (let* ([b (shown)] [text (lambda () (buffers:text-between (buffers:document b) 0 (document:length (buffers:document b))))] [before (text)])
    (check-equal? '("a quit ended it, so 4 inputs typed after it were not run")
      (map condition-message
        (test-runner:reports-during
          (lambda ()
            (projects-test/trees:finding-slowly
              (lambda ()
                (test-user:press-together! "C-x p f d e e p")
                (test-runner:wait-until (lambda () (web:command-waits? (test-user:client))))
                (test-user:press-together! "C-g z")
                (test-runner:wait-until (lambda () (not (string=? before (text)))))
                (test-runner:wait-for-batch)))))))
    (check-equal? (string-append "z" before) (text))
    (buffers:kill! b)))

(test "C-x p f matches as its category's default styles say, substring, until the user chooses styles"
  (visit! "src/app/lib/a.ss")
  (options:set! completion:styles (list completion:prefix))
  (test-user:press! "C-x p f")
  (test-user:type! "deep/b")
  (check-equal? '() (completion-test/picking:choices))
  (check-equal? '() (completion-test/picking:quit!))
  (options:unset! completion:styles))

(test "C-x p f previews the selected file in the selected view, and a quit puts the view back"
  (visit! "src/app/lib/a.ss")
  (let ([v (view)])
    (test-user:press! "C-x p f")
    (test-user:type! "deep/b")
    (check-equal? '("lib/deep/b.ss") (completion-test/picking:choices))
    (test-runner:wait-until (lambda () (equal? (path "src/app/lib/deep/b.ss") (files:path (views:buffer v)))))
    (check (views:previewing? v)))
  (check-equal? '() (completion-test/picking:quit!))
  (check-equal? (path "src/app/lib/a.ss") (shown-path)))

(test "what code passes is checked"
  (let ([app (projects:find (path "src/app"))])
    (check (completion:source? (project-commands:files app #f)))
    (check-raises assertion-violation? (project-commands:files "app" #f))
    (check-raises assertion-violation? (project-commands:buffers app 'view))
    (for-each (lambda (command) (check-raises assertion-violation? (command "app")))
              (list project-commands:compile project-commands:shell-command project-commands:async-shell-command
                    project-commands:execute-extended-command project-commands:visit-root))))

(test "a source of project-commands:file-sources may offer buffers, and C-x p f shows the buffer chosen"
  (let* ([notes (buffers:make "project notes" "n\n")]
         [offer (lambda (project display-view)
                  (completion:source (candidates (vector (cons (string-append (projects:name project) " notes") notes)))))])
    (visit! "src/app/lib/a.ss")
    (options:set! project-commands:file-sources (list project-commands:files offer))
    (test-user:press! "C-x p f")
    (test-user:type! "app notes")
    (check-equal? '("app notes") (completion-test/picking:choices))
    (completion-test/picking:press-until-ended! "RET" project-commands:find-file)
    (options:unset! project-commands:file-sources)
    (check (eq? notes (shown)))))

(test "C-x p b offers the project's buffers alone, the current one last, and shows the one chosen"
  (for-each (lambda (name) (files:visit (path name))) '("hg-thing/a.txt" "src/app/README"))
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p b")
  (check-equal? "Switch to buffer: " (question))
  (let ([choices (completion-test/picking:choices)])
    (check-equal? "a.ss" (car (last-pair choices)))
    (check-equal? '("README" "b.ss") (list-sort string<? (remove "a.ss" choices))))
  (test-user:type! "READ")
  (completion-test/picking:press-until-ended! "RET" project-commands:switch-to-buffer)
  (check-equal? (path "src/app/README") (shown-path)))

(define (titled-choices)
  (let* ([s (completion-test/picking:session)] [texts (completion-test/picking:choices)])
    (map (lambda (m text) (cons (completion:title s m) text)) (completion-test/sessions:matches s) texts)))

(test "with the current project's sources in buffer-picker:sources, C-x b hides them until p SPC, which lists the project's buffers and recent files"
  (for-each (lambda (name) (let ([b (files:buffer-visiting (path name))]) (when b (buffers:kill! b))))
            '("src/app/lib/deep/b.ss" "notes/n.txt"))
  (for-each (lambda (name) (buffers:kill! (files:visit (path name)))) '("src/app/lib/deep/b.ss" "notes/n.txt"))
  (files:visit (path "src/app/README"))
  (visit! "src/app/lib/a.ss")
  (options:set! buffer-picker:sources
    (list buffer-picker:buffers project-commands:current-project-buffers project-commands:current-project-recent-files))
  (test-user:press! "C-x b")
  (check-equal? '("Buffers") (remove-duplicates (map car (titled-choices))))
  (test-user:type! "p ")
  (check-equal? "Project" (completion:narrowed (completion-test/picking:session)))
  (let ([groups (titled-choices)])
    (check (member '("Buffers" . "README") groups))
    (check-equal? '("Buffers" . "a.ss") (car (last-pair (filter (lambda (g) (equal? (car g) "Buffers")) groups))))
    (check-equal? '(("Recent files" . "lib/deep/b.ss"))
                  (filter (lambda (g) (equal? (car g) "Recent files")) groups)))
  (test-user:type! "deep")
  (completion-test/picking:choices)
  (completion-test/picking:press-until-ended! "RET" buffer-picker:switch-to-buffer)
  (check-equal? (path "src/app/lib/deep/b.ss") (shown-path))
  (options:unset! buffer-picker:sources))

(test "outside a project the current project's sources are empty, and C-x b asks for no project"
  (visit! "notes/n.txt")
  (options:set! buffer-picker:sources
    (list buffer-picker:buffers project-commands:current-project-buffers project-commands:current-project-recent-files))
  (test-user:press! "C-x b")
  (check-equal? "Switch to buffer: " (question))
  (test-user:type! "p ")
  (check-equal? (list "Project" '()) (list (completion:narrowed (completion-test/picking:session)) (completion-test/picking:choices)))
  (check-equal? '() (completion-test/picking:quit!))
  (options:unset! buffer-picker:sources)
  (check-raises assertion-violation? (project-commands:current-project-buffers 'view))
  (check-raises assertion-violation? (project-commands:current-project-recent-files 'view)))

(test "p SPC places a recent file by the rule that places a buffer: a nested project's file is that project's, open or closed"
  (let ([inner (path "src/app/libs/lib/lib.ss")] [open (path "src/app/libs/lib/vendor/inner/inner.ss")])
    (let ([b (files:buffer-visiting inner)]) (when b (buffers:kill! b)))
    (buffers:kill! (files:visit inner))
    (files:visit open)
    (visit! "src/app/lib/a.ss")
    (options:set! buffer-picker:sources
      (list buffer-picker:buffers project-commands:current-project-buffers project-commands:current-project-recent-files))
    (let ([p-rows (lambda ()
                    (test-user:press! "C-x b")
                    (test-user:type! "p ")
                    (let ([rows (titled-choices)])
                      (check-equal? '() (completion-test/picking:quit!))
                      rows))])
      (let ([rows (p-rows)])
        (check (member '("Recent files" . "libs/lib/lib.ss") rows))
        (check (member '("Buffers" . "inner.ss") rows)))
      (options:set! projects:merge-submodules? #f)
      (projects:find (map path-parent (list inner open (path "src/app/lib/a.ss"))))
      (let ([rows (p-rows)])
        (check (not (member '("Recent files" . "libs/lib/lib.ss") rows)))
        (check (not (member '("Buffers" . "inner.ss") rows))))
      (options:unset! projects:merge-submodules?))
    (options:unset! buffer-picker:sources)
    (buffers:kill! (files:buffer-visiting open))))

(test "C-x b opens at once while finding is slow, with what is known, and starts no search beside one that runs"
  (for-each (lambda (name) (projects-test/trees:write-file! name "x\n")) '("fresh/.hg/store" "fresh/one.txt" "fresh/in/.hg/store" "fresh/in/deep/b.txt"))
  (buffers:kill! (files:visit (path "fresh/in/deep/b.txt")))
  (visit! "fresh/one.txt")
  (options:set! buffer-picker:sources
    (list buffer-picker:buffers project-commands:current-project-buffers project-commands:current-project-recent-files))
  (let* ([searches 0] [longest 0]
         [count (lambda (next . arguments) (when (= 5 (length arguments)) (set! searches (+ searches 1))) (apply next arguments))]
         [p-rows (lambda ()
                   (let ([start (real-time)])
                     (test-user:press-together! "C-x b")
                     (test-runner:wait-until completion-test/picking:session)
                     (set! longest (max longest (- (real-time) start))))
                   (test-user:type! "p ")
                   (let ([rows (map cdr (titled-choices))])
                     (check-equal? '() (completion-test/picking:quit!))
                     rows))])
    (projects-test/trees:finding-slowly .8
      (lambda ()
        (advice-add! jobs:start count)
        (check-equal? '(() () 1) (let* ([first (p-rows)] [second (p-rows)]) (list first second searches)))
        (test-runner:wait-until (lambda () (projects:found (path "fresh/"))))
        (check-equal? '(("in/deep/b.txt" "one.txt") ("in/deep/b.txt" "one.txt") 2)
          (let* ([first (p-rows)] [second (p-rows)]) (list (list-sort string<? first) (list-sort string<? second) searches)))
        (test-runner:wait-until (lambda () (projects:found (path "fresh/in/deep/"))))
        (check-equal? '("one.txt") (p-rows))
        (advice-remove! jobs:start count)
        (check (< longest 500)))))
  (options:unset! buffer-picker:sources))

(define (compile-pwd! keys)
  (visit! "src/app/lib/a.ss")
  (test-user:press! keys)
  (test-user:press! "C-a C-k")
  (test-user:type! "pwd")
  (test-user:press! "RET"))

(test "C-x p c compiles in the project's root, in *compilation* unless project-commands:compile-buffer-name names one"
  (compile-pwd! "C-x p c")
  (let ([b (buffers:find "*compilation*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b)))
  (options:set! project-commands:compile-buffer-name (lambda (project) (string-append "*compile " (projects:name project) "*")))
  (compile-pwd! "C-x p c")
  (options:unset! project-commands:compile-buffer-name)
  (let ([b (buffers:find "*compile app*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b))))

(test "C-x p ! runs a shell command in the project's root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p !")
  (test-user:type! "pwd")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () (equal? (path "src/app") (shell-commands-test:message)))))

(test "C-x p & runs an async shell command in the project's root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p &")
  (test-user:type! "pwd")
  (test-user:press! "RET")
  (let ([b (buffers:find "*Async Shell Command*")])
    (shell-commands-test:ended b)
    (check-equal? (path "src/app") (shell-commands-test:output b))))

(define read-folder #f)

(commands:define-command (note-folder)
  "Notes files:directory of the current buffer."
  (set! read-folder (files:directory)))

(test "C-x p x runs a command with M-x, the project's root its folder"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p x")
  (test-user:type! "note-folder")
  (test-user:press! "RET")
  (test-runner:wait-until (lambda () read-folder))
  (check-equal? (path "src/app/") read-folder))

(test "C-x p d visits a folder of the project, chosen by its path from the root"
  (visit! "src/app/lib/a.ss")
  (test-user:press! "C-x p d")
  (check-equal? "Find folder in ~/src/app/: " (question))
  (check-equal? (list completion:relative-file-category) (completion:session-categories (completion-test/picking:session)))
  (let ([choices (completion-test/picking:choices)])
    (check (for-all (lambda (folder) (member folder choices)) '("./" "lib/" "lib/deep/" "libs/lib/vendor/" "libs/lib/vendor/inner/"))))
  (test-user:type! "lib/deep/")
  (completion-test/picking:press-until-ended! "RET" project-commands:find-folder)
  (check-equal? (path "src/app/lib/deep/") (files:directory (shown))))

(test "C-x p D visits the project's root"
  (visit! "src/app/lib/deep/b.ss")
  (completion-test/picking:press-until-ended! "C-x p D" project-commands:visit-root)
  (check-equal? (path "src/app/") (files:directory (shown))))

(test "outside a project a command asks for a folder, and a folder in no project is a project of itself, listed with find, whose buffers are those under it"
  (visit! "notes/n.txt")
  (test-user:press! "C-x p D")
  (check-equal? "Project folder: " (question))
  (completion-test/picking:press-until-ended! "RET" project-commands:visit-root)
  (check-equal? (path "notes/") (files:directory (shown)))
  (visit! "notes/n.txt")
  (test-user:press! "C-x p f")
  (test-user:press! "RET")
  (check-equal? "Find file in ~/notes/: " (question))
  (check-equal? '("n.txt" "proj/.project" "proj/p.txt") (list-sort string<? (completion-test/picking:choices)))
  (check-equal? '() (completion-test/picking:quit!))
  (files:visit (path "notes/proj/p.txt"))
  (visit! "notes/n.txt")
  (test-user:press! "C-x p b")
  (test-user:press! "RET")
  (check-equal? "Switch to buffer: " (question))
  (check-equal? '("~/notes/" "p.txt" "n.txt") (completion-test/picking:choices))
  (test-user:type! "p.txt")
  (completion-test/picking:press-until-ended! "RET" project-commands:switch-to-buffer)
  (check-equal? (path "notes/proj/p.txt") (shown-path)))

(test "C-x p k kills the project's buffers once told yes, and no other project's"
  (let ([outside (files:visit (path "notes/n.txt"))] [a (files:visit (path "src/app/lib/a.ss"))] [b (files:visit (path "src/app/lib/deep/b.ss"))])
    (define (kill-answering! answer)
      (let ([asked '()])
        (options:with ([ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) answer)]
                       [ask:message-writer (lambda (text) (void))])
          (project-commands:kill-buffers (projects:find (path "src/app"))))
        asked))
    (let ([count (length (projects:buffers (projects:find (path "src/app"))))])
      (check-equal? (list (format "Kill ~a buffers in app? " count)) (kill-answering! #f)))
    (check-equal? '(#t #t) (map buffers:live? (list a b)))
    (kill-answering! #t)
    (check-equal? '(#f #f #t) (map buffers:live? (list a b outside)))))
