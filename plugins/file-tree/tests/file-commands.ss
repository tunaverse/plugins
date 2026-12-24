#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (ask) (commands) (keys) (files attributes) (buffers) (views) (layout) (minibuffer) (runs) (files) (ui)
        (file-operations) (shell-commands) (file-tree) (files-test) (files-test trash) (file-tree-test))

(define make! file-tree-test:make!)
(define wait-shown file-tree-test:wait-shown)
(define go! file-tree-test:go!)
(define press! file-tree-test:press!)
(define marked file-tree-test:marked)

(options:set! runs:shell '("/bin/sh" "-c"))

(define (said-by keys)
  (files-test:questions)
  (files-test:take-said!)
  (press! keys)
  (let ([said '()])
    (test-runner:wait-until (lambda () (set! said (files-test:take-said!)) (pair? said)))
    (file-tree-test:quiet!)
    (list (files-test:questions) said)))

(define (pattern! text)
  (options:set! ask:line-with-history-reader (lambda (question initial history) ((files-test:answer text) question))))

(define (typed key line)
  (test-user:press! key)
  (test-runner:wait-until minibuffer:current-prompt)
  (let ([question (minibuffer:prompt-question (minibuffer:current-prompt))])
    (test-user:type! line)
    (press! "RET")
    question))

(make! "~/t/open/a.log" "~/t/open/b.txt" "~/t/shut/c.log" "~/t/d.log" "~/t/e.txt")

(define b (file-tree-test:plant! "Commands" '("~/t") '("~/t/open" "~/t/shut" "~/t/d.log" "~/t/e.txt")))

(define rows '("~/t/open" "~/t/open/a.log" "~/t/open/b.txt" "~/t/shut" "~/t/d.log" "~/t/e.txt"))

(file-tree-test:open! b "~/t/open" rows)

(test "the tree binds dired's commands on files, but for ="
  (check-equal? (list shell-commands:shell-command-on-files shell-commands:async-shell-command-on-files file-operations:make-symbolic-link
                      file-tree:mark-matching file-tree:flag-matching file-operations:rename-matching)
    (map (lambda (key) (keys:lookup-in (list file-tree:keymap) key)) '("!" "&" "S" "% m" "% d" "% R")))
  (check (not (commands:command? (keys:lookup-in (list file-tree:keymap ui:tree-keymap) "=")))))

(test "% m and % d mark the rows shown whose name matches, no file under a closed folder, and a prefix argument unmarks them"
  (pattern! "log|t")
  (check-equal? '(("Mark files (regexp): ") ("5 matching files marked")) (said-by "% m"))
  (check-equal? '("~/t/open/a.log" "~/t/open/b.txt" "~/t/shut" "~/t/d.log" "~/t/e.txt") (marked b #\*))
  (check-equal? '(("Mark files (regexp): ") ("0 matching files marked")) (said-by "% m"))
  (pattern! "txt$")
  (check-equal? '(("Unmark files (regexp): ") ("2 matching files unmarked")) (said-by "C-u % m"))
  (pattern! "log$")
  (check-equal? '(("Flag for deletion (regexp): ") ("2 matching files flagged")) (said-by "% d"))
  (check-equal? '(("~/t/open/a.log" "~/t/d.log") ("~/t/shut")) (list (marked b #\D) (marked b #\*)))
  (press! "U"))

(test "with a region, % m looks at its rows alone"
  (go! "~/t/open/b.txt")
  (press! "C-SPC n n n")
  (pattern! "log|txt")
  (check-equal? '(("Mark files (regexp): ") ("2 matching files marked")) (said-by "% m"))
  (check-equal? '(("~/t/open/b.txt" "~/t/d.log") #f) (list (marked b #\*) (views:mark (file-tree-test:view)))))

(test "! runs on the marked rows, named from the folder that holds them all, and the tree shows what it made"
  (check-equal? "! on * [2 files]: " (typed "!" "cp ? `?`.new"))
  (wait-shown b '("~/t/open" "~/t/open/a.log" "~/t/open/b.txt" "~/t/open/b.txt.new" "~/t/shut" "~/t/d.log" "~/t/d.log.new" "~/t/e.txt"))
  (press! "U")
  (go! "~/t/open/b.txt.new")
  (check-equal? "& on b.txt.new: " (typed "&" "rm"))
  (wait-shown b '("~/t/open" "~/t/open/a.log" "~/t/open/b.txt" "~/t/shut" "~/t/d.log" "~/t/d.log.new" "~/t/e.txt"))
  (check-equal? (string-append (files-test:expand "~/t/open") "/") (files:directory (buffers:find "*Async Shell Command*"))))

(test "S links the row's file into a folder and puts point on the link"
  (go! "~/t/e.txt")
  (options:set! ask:file-name-reader (files-test:answer "~/t/open/"))
  (check-equal? '(("Symlink e.txt from: ") ("Linked 1 file")) (said-by "S"))
  (file-tree-test:wait-at "~/t/open/e.txt")
  (check-equal? (files-test:expand "~/t/e.txt") (file-attributes-target (read-file-attributes (files-test:expand "~/t/open/e.txt")))))

(test "% R renames the marked rows by pattern, in the folder each is in, and they stay marked"
  (pattern! "\\.log")
  (said-by "% m")
  (options:set! ask:line-reader (files-test:answer ".old") ask:multiple-choice-reader (files-test:pressing "!"))
  (check-equal? '(("Rename from (regexp): " "Rename \\.log to: " "Rename a.log to a.old? ") ("Moved 3 files")) (said-by "% R"))
  (wait-shown b '("~/t/open" "~/t/open/a.old" "~/t/open/b.txt" "~/t/open/e.txt" "~/t/shut" "~/t/d.old" "~/t/d.old.new" "~/t/e.txt"))
  (check-equal? '(("~/t/open/a.old" "~/t/d.old" "~/t/d.old.new") #t) (list (marked b #\*) (files-test:exists? "~/t/shut/c.log")))
  (press! "U"))

(test "each command refuses a root"
  (make! "~/u/")
  (file-tree-test:plant! "Roots" '("~/u") '("~/u"))
  (for-each
    (lambda (keys) (check-equal? '("Cannot operate on a root folder") (file-tree-test:messages (lambda () (press! keys)))))
    '("!" "&" "S" "% R")))
