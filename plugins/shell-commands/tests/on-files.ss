#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (hooks) (tables) (ask) (commands) (keys) (modes) (buffers) (document) (views) (layout) (minibuffer)
        (processes) (runs) (files) (file-operations) (shell-commands) (shell-commands-test))

(tables:define-table keymap "Keys in a buffer whose commands act on the paths chosen here.")
(hooks:define-hook mode-hook "Called in each such buffer.")
(modes:define-major-mode mode (parent modes:special) (lighter "Chosen") (keymap keymap) (hook mode-hook))

(define home-path shell-commands-test:home-path)

(define chosen '())

(define (choose! . names) (set! chosen (map (lambda (name) (home-path (string-append "w/" name))) names)))

(tables:set! file-operations:path-finders mode (lambda (view prefix) chosen))
(keys:bind! keymap "!" shell-commands:shell-command-on-files)
(keys:bind! keymap "&" shell-commands:async-shell-command-on-files)

(shell-commands-test:folder! "w")
(shell-commands-test:folder! "w/in")
(shell-commands-test:write-file! "w/a.txt" "1\n")
(shell-commands-test:write-file! "w/b.txt" "1\n2\n")
(shell-commands-test:write-file! "w/in/c.txt" "1\n2\n3\n")

(define b (buffers:make "chosen" "text\n"))
(modes:set-major-mode mode b)
(layout:switch-to-buffer b)

(define asked '())
(define answer #t)
(options:set! ask:y-or-n-reader (lambda (question) (set! asked (cons question asked)) answer))

(define (question) (minibuffer:prompt-question (minibuffer:current-prompt)))

(define (type! key line)
  (test-user:press! key)
  (test-runner:wait-until minibuffer:current-prompt)
  (let ([q (question)])
    (test-user:type! line)
    (test-user:press! "RET")
    q))

;; The output of LINE typed at !, once its command has ended.
(define (output line)
  (let ([ended? #f])
    (define (end command) (when (eq? command shell-commands:shell-command-on-files) (set! ended? #t)))
    (hooks:add! commands:after-command end)
    (type! "!" line)
    (test-runner:wait-until (lambda () ended?))
    (hooks:remove! commands:after-command end)
    (test-user:settle)
    (shell-commands-test:output-text)))

(test "! on one file asks naming it, adds its name to the line, runs in its folder and shows output as M-! does"
  (choose! "a.txt")
  (check-equal? "! on a.txt: " (type! "!" "cat"))
  (test-runner:wait-until (lambda () (equal? "1" (shell-commands-test:message))))
  (check-equal? "cat" (car (shell-commands:shell-command-history)))
  (check-equal? (string-append (home-path "w") "/") (files:directory (buffers:find "*Shell Command Output*"))))

(test "on several files the line runs once for each, its name at the end or for each lone ?, or once with every name for each lone *"
  (choose! "a.txt" "b.txt")
  (check-equal? "! on * [2 files]: " (begin (test-user:press! "!") (test-runner:wait-until minibuffer:current-prompt) (question)))
  (check-equal? "a.txt\nb.txt\n" (document:text (buffers:document (buffers:find " *Marked Files*"))))
  (test-user:press! "C-g")
  (check-equal? "x a.txt\nx b.txt\n" (output "echo x"))
  (check-equal? "<a.txt> a.txt end\n<b.txt> b.txt end\n" (output "echo \"<\"`?`\">\" ? end"))
  (check-equal? "x a.txt b.txt y a.txt b.txt\n" (output "echo x * y *"))
  (check-equal? "a.txt\nb.txt\n" (output "echo ;")))

(test "names are quoted, and one with a leading dash is no switch"
  (let ([names '("two words" "it's \"q\"" "-n" "é日本" "a;b&c$(d)*" "line\nbreak")])
    (for-each (lambda (name) (shell-commands-test:write-file! (string-append "w/" name) (string-append name "."))) names)
    (apply choose! names)
    (check-equal? "two words.it's \"q\".-n.é日本.a;b&c$(d)*.line\nbreak." (output "cat *"))
    (check-equal? "two words.it's \"q\".-n.é日本.a;b&c$(d)*.line\nbreak." (output "cat"))
    (check-equal? "[two words]\n[it's \"q\"]\n[./-n]\n[é日本]\n[a;b&c$(d)*]\n[line\nbreak]\n" (output "printf '[%s]\\n' ?"))))

(test "files of several folders are named from the folder that holds them all, where the line runs"
  (choose! "in/c.txt" "a.txt")
  (check-equal? (string-append "in/c.txt a.txt\n" (home-path "w") "\n") (output "echo * ; pwd"))
  (choose! "in/c.txt")
  (check-equal? (string-append "c.txt\n" (home-path "w/in") "\n") (output "echo ? ; pwd")))

(define (refusal line) (test-runner:shown-reports-during (lambda () (type! "!" line) (test-user:settle))))

(test "a line in which both stand for files is refused, as is an empty one"
  (choose! "a.txt" "b.txt")
  (check-equal? '((shell-commands:shell-command-on-files "* and ? cannot both stand for files in one line"))
    (refusal "echo * ?"))
  (for-each
    (lambda (line)
      (check-equal? '((shell-commands:shell-command-on-files "no command line"))
        (refusal line)))
    '(" " ";" "&" " ;& ")))

(test "a * or ? the shell will read is asked about, one of them only, and a no runs nothing"
  (choose! "a.txt")
  (set! asked '())
  (check-equal? "a.txt b.txt a.txt\n" (output "printf '%s %s %s\\n' [ab].tx*"))
  (output "echo a.t?? b.*")
  (check-equal? '("1 occurrence of `*` will not be substituted. Proceed? " "1 occurrence of `*` will not be substituted. Proceed? ") asked)
  (set! asked '())
  (set! answer #f)
  (type! "!" "touch ran a?? b?t")
  (test-runner:wait-until (lambda () (equal? "(No command run)" (shell-commands-test:message))))
  (check-equal? '(("4 occurrences of `?` will not be substituted. Proceed? ") #f)
    (list (begin (set! asked '()) (type! "!" "echo ??? a?") (test-runner:wait-until (lambda () (pair? asked))) asked) (file-exists? (home-path "w/ran"))))
  (set! answer #t))

(test "a command that fails with no output says so"
  (choose! "a.txt")
  (type! "!" "test -d")
  (test-runner:wait-until (lambda () (equal? "(Shell command failed with code 1 and no output)" (shell-commands-test:message)))))

(define (running? part)
  (exists (lambda (p) (exists (lambda (word) (equal? word part)) (processes:command-line p))) (processes:all)))

(test "C-g stops a command ! waits for"
  (choose! "a.txt")
  (type! "!" "sleep 30; echo")
  (test-runner:wait-until (lambda () (running? "sleep 30; echo a.txt")))
  (test-user:press! "C-g")
  (test-runner:wait-until (lambda () (not (running? "sleep 30; echo a.txt"))))
  (check-equal? "Quit" (shell-commands-test:message)))

(define (async key line)
  (let ([q (type! key line)])
    (test-user:settle)
    (let ([run (buffers:find "*Async Shell Command*")])
      (list q (shell-commands-test:ended run) (shell-commands-test:output run) (shell-commands-test:header-folder run)))))

(test "& runs in a buffer of its own: once with every name for *, else for every file at once, waiting for all, or one after another for a line that ends in ;"
  (choose! "a.txt" "b.txt")
  (check-equal? '("& on * [2 files]: " 0 "a.txt b.txt" "~/w/") (async "&" "echo *"))
  ;; Each waits for the other to start, so in turn they would never end.
  (check-equal? 0 (cadr (async "&" "f() { touch \"$1.on\"; until [ -e a.txt.on ] && [ -e b.txt.on ]; do sleep 0.02; done; }; f")))
  (check-equal? "a.txt\nb.txt" (caddr (async "&" "sleep 0.05; echo ;")))
  (check-equal? "a.txt\nb.txt" (caddr (async "!" "echo ;&")))
  (check-equal? "& on a.txt: " (begin (choose! "a.txt") (car (async "&" "echo &")))))

(test "a run of & ends when its last file has, whichever that is"
  (choose! "a.txt" "b.txt")
  ;; With its output sent elsewhere, a file's command holds nothing of
  ;; the run's open, so only the shell keeps the run going.
  (async "&" "f() { if [ $1 = a.txt ]; then exec > /dev/null 2>&1; until [ -e over ]; do sleep 0.02; done; sleep 0.3; touch last; else touch over; fi; }; f")
  (check (file-exists? (home-path "w/last"))))

(test "a single file's run keeps its exit status"
  (choose! "a.txt")
  (check-equal? 3 (cadr (async "&" "exit 3; echo"))))
