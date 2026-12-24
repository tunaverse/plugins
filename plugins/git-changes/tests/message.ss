#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (sidebar) (buffers) (document) (views) (layout) (git) (git-mode) (git-commit) (git-changes) (git-status-test) (git-changes-test))

(define write! git-changes-test:write!)
(define edit! git-changes-test:edit!)
(define git! git-changes-test:git!)
(define press! git-changes-test:press!)
(define groups git-changes-test:groups)
(define text git-changes-test:box-text)
(define step git-changes-test:step)
(define message! git-changes-test:write-message!)

(sidebar:add! "Source Control" 'source-control (list git-changes:message git-changes:buffer))

(define (reports-of thunk) (git-status-test:reports-during thunk))

(define (refresh!) (git-changes:refresh) (git-changes-test:settle!))

(define (sample! name)
  (git-changes-test:init! name "a.txt" "b.txt" "c.txt")
  (for-each (lambda (f) (edit! (string-append name "/" f))) '("a.txt" "b.txt"))
  (git! name "add" "a.txt")
  (git-changes-test:visit! (string-append name "/a.txt"))
  (git-changes-test:show!)
  (git-changes-test:go-to-box!))

(test "the box is one line that names the branch, and the button says what C-c C-c commits"
  (sample! "one")
  (check-equal? '("" "Message for main" "Commit" "Commit 1 file on main  C-c C-c" #f)
                (list (text) (git-changes-test:placeholder) (step) (git-changes-test:step-why) (git-changes-test:greyed?))))

(test "C-c C-c commits what is staged with the message typed, less the blank lines around it, empties the box and leaves the selection there"
  (test-user:type! "Rename the guide")
  (check-equal? #f (git-changes-test:placeholder))
  (message! "\n\nRename the guide\n\nIts old name.\n\n")
  (press! "C-c C-c")
  (check-equal? "Rename the guide\n\nIts old name.\n\n" (git-changes-test:last-message "one"))
  (check-equal? '("" (("Changes" "b.txt")) "Commit all" #t)
                (list (text) (groups) (step) (eq? (layout:selected-view) (git-changes-test:box-view)))))

(test "M-p brings the committed message back, and undo gives the text that was there"
  (press! "M-p")
  (check-equal? "Rename the guide\n\nIts old name." (text))
  (press! "C-/")
  (check-equal? "" (text)))

(define (asked) (git-status-test:take-asked!))

(define (commit-as! text)
  (message! text)
  (press! "C-c C-c"))

(test "lines that start with #, trailers, letters beyond ASCII and 200 lines reach the commit as they were typed"
  (sample! "texts")
  (for-each
    (lambda (text)
      (edit! "texts/a.txt")
      (git! "texts" "add" "a.txt")
      (press! "C-c C-k")
      (git-changes-test:go-to-box!)
      (commit-as! text)
      (check-equal? (string-append text "\n\n") (git-changes-test:last-message "texts")))
    (list "#12: a title\n\n# heading\nbody"
          "Übergröße ✓ 日本語\n\nnaïve 😀"
          (string-append "Long\n\n" (apply string-append (map (lambda (i) (format "line ~a\n" i)) (iota 198))) "end")))
  (edit! "texts/a.txt")
  (git! "texts" "add" "a.txt")
  (message! "#7 signed")
  (press! "C-c C-s")
  (check-equal? "#7 signed\n\nSigned-off-by: Tuna <tuna@example.org>" (text))
  (press! "C-c C-c")
  (check-equal? "#7 signed\n\nSigned-off-by: Tuna <tuna@example.org>\n\n" (git-changes-test:last-message "texts")))

(test "with nothing staged the button says Commit all; it asks beside the diff, a no commits nothing and keeps the message, and a yes commits every tracked file"
  (sample! "all")
  (git! "all" "reset" "-q")
  (refresh!)
  (check-equal? '("Commit all" "Nothing is staged. Commit 2 files on main  C-c C-c") (list (step) (git-changes-test:step-why)))
  (git-status-test:answer! #f #t)
  (commit-as! "Everything")
  (check-equal? '(("Nothing staged.  Commit all uncommitted changes? ") "Everything" "base\n\n")
                (list (asked) (text) (git-changes-test:last-message "all")))
  (press! "C-c C-c")
  (check-equal? '(("Nothing staged.  Commit all uncommitted changes? ") "" "Everything\n\n" (("No changes")))
                (list (asked) (text) (git-changes-test:last-message "all") (groups))))

(test "with only untracked files, and with no change, there is nothing to commit: the button is greyed, its tooltip says why, and C-c C-c says it"
  (write! "all/new.txt" "x\n")
  (refresh!)
  (message! "Later")
  (check-equal? '("Commit" #t "Only untracked files. Stage those to commit") (list (step) (git-changes-test:greyed?) (git-changes-test:step-why)))
  (check-equal? '((git-changes:commit "Only untracked files. Stage those to commit")) (reports-of (lambda () (press! "C-c C-c"))))
  (delete-file (git-changes-test:path "all/new.txt"))
  (refresh!)
  (check-equal? '("Commit" #t "No changes" "Later") (list (step) (git-changes-test:greyed?) (git-changes-test:step-why) (text)))
  (git-changes-test:click-in-box! "git-changes-commit")
  (check-equal? "Everything\n\n" (git-changes-test:last-message "all"))
  (press! "C-c C-k"))

(test "C-c C-k empties the box, keeps its text in the history and goes to the list; with nothing in it, it goes there too"
  (sample! "given-up")
  (message! "Half a thought")
  (press! "C-c C-k")
  (check-equal? '("" "Half a thought" #t) (list (text) (car (git-commit:messages)) (eq? (git-changes-test:view) (layout:selected-view))))
  (git-changes-test:go-to-box!)
  (press! "C-c C-k")
  (check (eq? (git-changes-test:view) (layout:selected-view))))

(test "a second line with text asks before the commit, and a no commits nothing"
  (sample! "style")
  (git-status-test:answer! #f)
  (commit-as! "One\ntwo")
  (check-equal? '(("Second line is not empty.  Commit anyway? ") "base\n\n" "One\ntwo" "Commit")
                (list (asked) (git-changes-test:last-message "style") (text) (step))))

(test "C-c C-c in an empty box opens git's message buffer in the user's window, beside the diff"
  (sample! "empty")
  (test-user:press! "C-c C-c")
  (let ([m (git-status-test:wait-until-shown "COMMIT_EDITMSG")])
    (check (eq? (layout:selected-view) (git-changes-test:users-view)))
    (test-runner:wait-until (lambda () (exists (lambda (b) (and (git-status-test:contains? (buffers:name b) "git-diff") (pair? (views:showing b)))) (buffers:all))))
    (buffers:replace! m 1 1 "From git's buffer\n")
    (press! "C-c C-c")
    (check-equal? "From git's buffer\n\n" (git-changes-test:last-message "empty"))
    (check-equal? '("" "From git's buffer") (list (text) (car (git-commit:messages))))))

(test "messages sent from the box and from git's buffer are one history, whose steps are the same in both, and one edited since is saved before the next step"
  (git-changes-test:go-to-box!)
  (press! "M-p")
  (check-equal? "From git's buffer" (text))
  (press! "M-p")
  (check-equal? "Half a thought" (text))
  (test-user:type! "X")
  (press! "M-p")
  (check-equal? '("From git's buffer" "XHalf a thought") (list (text) (car (git-commit:messages))))
  (press! "C-c C-k"))

(define (git-buffers-message m)
  (let ([t (document:text (buffers:document m))])
    (let loop ([i 0])
      (cond
        [(or (= i (string-length t)) (char=? #\# (string-ref t i))) (substring t 0 (max 0 (- i 1)))]
        [else (loop (+ i 1))]))))

(define (walk text)
  (reverse
    (fold-left (lambda (texts keys) (git-status-test:press-done! keys) (cons (text) texts)) '() '("M-p" "M-p" "M-p" "M-n" "M-n"))))

(test "the same keys go through the same messages in the box and in git's buffer"
  (sample! "two-places")
  (commit-as! "From the box")
  (let ([in-box (walk text)])
    (check-equal? '("From the box" "From git's buffer" "XHalf a thought" "From git's buffer" "From the box") in-box)
    (press! "C-c C-k")
    (git! "two-places" "add" "b.txt")
    (refresh!)
    (git-changes-test:go-to-box!)
    (test-user:press! "C-c C-c")
    (let ([m (git-status-test:wait-until-shown "COMMIT_EDITMSG")])
      (check-equal? in-box (walk (lambda () (git-buffers-message m)))))
    (press! "C-c C-k")))

(test "git-commit:arguments are the box's too: they stand in its note without --verbose, a typed commit is made with them, and Cancel leaves them out of it alone"
  (sample! "configured")
  (options:set! git-commit:arguments '("--verbose" "--signoff"))
  (test-user:settle)
  (check-equal? "With --signoff" (git-changes-test:note))
  (commit-as! "Signed")
  (check-equal? "Signed\n\nSigned-off-by: Tuna <tuna@example.org>\n\n" (git-changes-test:last-message "configured"))
  (git! "configured" "add" "b.txt")
  (refresh!)
  (git-changes-test:click-link! "Cancel")
  (check-equal? #f (git-changes-test:note))
  (commit-as! "Unsigned")
  (check-equal? "Unsigned\n\n" (git-changes-test:last-message "configured"))
  (edit! "configured/a.txt")
  (refresh!)
  (check-equal? '("With --signoff" "Commit all") (list (git-changes-test:note) (step)))
  (asked)
  (git-status-test:answer! #t)
  (commit-as! "All signed")
  (check-equal? '(1 "All signed\n\nSigned-off-by: Tuna <tuna@example.org>\n\n") (list (length (asked)) (git-changes-test:last-message "configured")))
  (options:unset! git-commit:arguments))

(test "with --all among the arguments the button says Commit all and counts every file once, also when one is staged since"
  (sample! "whole")
  (git! "whole" "reset" "-q")
  (refresh!)
  (git-changes-test:show!)
  (git-status-test:answer! #t)
  (press! "c c")
  (git! "whole" "add" "a.txt")
  (edit! "whole/a.txt")
  (refresh!)
  (check-equal? '("Commit all" "Commit 2 files on main  C-c C-c" "With --all") (list (step) (git-changes-test:step-why) (git-changes-test:note)))
  (commit-as! "Whole")
  (check-equal? '("Whole\n\n" "") (list (git-changes-test:last-message "whole") (git-changes-test:short "whole"))))
