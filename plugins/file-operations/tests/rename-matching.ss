#!tuna
(import (tuna) (test) (test-user) (test-runner) (options) (ask) (search) (saved) (buffers) (minibuffer) (files) (files-test) (files-test trash) (file-operations)
        (file-operations-test))

(define asked-and-said file-operations-test:asked-and-said)

(define (answers! pattern replacement . keys)
  (options:set! ask:line-with-history-reader (lambda (question initial history) ((files-test:answer pattern) question))
               ask:line-reader (files-test:answer replacement)
               ask:multiple-choice-reader (lambda (question options)
                                            (let ([key (car keys)]) (set! keys (cdr keys)) ((files-test:pressing key) question options)))))

(define (names) (files-test:folder-files "~/n"))

(files-test:folder! "~/n")
(file-operations-test:write! "~/n/a-1.txt" "~/n/a-2.txt" "~/n/a-3.txt" "~/n/a-4.txt" "~/n/other.md")
(file-operations-test:open! "~/n/")

(test "each new name is shown and asked for: y renames, n skips, ! renames the rest; a name that does not match is left alone"
  (file-operations-test:choose! "~/n/a-1.txt" "~/n/a-2.txt" "~/n/other.md" "~/n/a-3.txt" "~/n/a-4.txt")
  (answers! "^a-([0-9])" "b\\1-\\&" "y" "n" "!")
  (check-equal? '(("Rename from (regexp): " "Rename ^a-([0-9]) to: " "Rename a-1.txt to b1-a-1.txt? " "Rename a-2.txt to b2-a-2.txt? "
                   "Rename a-3.txt to b3-a-3.txt? ")
                  ("Moved 3 files; declined a-2.txt"))
    (asked-and-said "%"))
  (check-equal? '(("y" "yes") ("n" "no") ("!" "all the rest") ("q" "quit")) (files-test:offered))
  (check-equal? '(("a-2.txt" "b1-a-1.txt" "b3-a-3.txt" "b4-a-4.txt" "other.md")
                  ((rename ("~/n/a-1.txt" "~/n/b1-a-1.txt") ("~/n/a-3.txt" "~/n/b3-a-3.txt") ("~/n/a-4.txt" "~/n/b4-a-4.txt"))))
    (list (names) (file-operations-test:take-operations!))))

(test "q ends the questions and renames no more; only the first match in a name is replaced"
  (file-operations-test:choose! "~/n/b1-a-1.txt" "~/n/b3-a-3.txt" "~/n/b4-a-4.txt")
  (answers! "[0-9]" "" "y" "q")
  (check-equal? '("Moved 1 file; declined b3-a-3.txt, b4-a-4.txt") (cadr (asked-and-said "%")))
  (check-equal? '("a-2.txt" "b-a-1.txt" "b3-a-3.txt" "b4-a-4.txt" "other.md") (names)))

(test "two files given one name, and a name that exists, are asked about before anything is overwritten"
  (files-test:folder! "~/two")
  (file-operations-test:write! "~/two/x1" "~/two/x2" "~/two/taken")
  (file-operations-test:choose! "~/two/x1" "~/two/x2")
  (options:set! ask:y-or-n-reader (files-test:replies #t #f))
  (answers! "x." "taken" "!")
  (check-equal? '(("Rename from (regexp): " "Rename x. to: " "Rename x1 to taken? " "Overwrite ~/two/taken? " "Overwrite ~/two/taken? ")
                  ("Moved 1 file; declined x2"))
    (asked-and-said "%"))
  (check-equal? '(("taken" "x2") "x1\n") (list (files-test:folder-files "~/two") (files-test:read-text "~/two/taken"))))

(test "with C-u 0 the whole path is matched, and the file may go to another folder; a missing one is refused"
  (files-test:folder! "~/to")
  (file-operations-test:choose! "~/two/x2")
  (answers! "/two/(.*)" "/to/new-\\1" "y")
  (check-equal? '(("Rename whole paths from (regexp): " "Rename /two/(.*) to: " "Rename ~/two/x2 to ~/to/new-x2? ") ("Moved 1 file"))
    (asked-and-said "C-u 0 %"))
  (check-equal? '("new-x2") (files-test:folder-files "~/to"))
  (file-operations-test:choose! "~/to/new-x2")
  (answers! "new-" "none/" "y")
  (check-equal? '("1 of 1 file failed: Cannot move new-x2: failed for ~/to/new-x2: no such file or directory") (cadr (asked-and-said "%"))))

(test "a replacement that starts with ~/ or / names the place the question shows, and one such as ~old a file in the same folder"
  (define (rename! name replacement)
    (file-operations-test:choose! (string-append "~/from/" name))
    (answers! "(.*)\\.txt" replacement "y")
    (list-ref (car (asked-and-said "%")) 2))
  (files-test:folder! "~/from")
  (file-operations-test:write! "~/from/s.txt" "~/from/t.txt" "~/from/u.txt")
  (check-equal? (list "Rename s.txt to ~/s2? " "Rename t.txt to ~/to/t2? " "Rename u.txt to ~u? ")
    (map rename! '("s.txt" "t.txt" "u.txt") (list "~/\\12" (string-append (files-test:expand "~/to") "/\\12") "~\\1")))
  (check-equal? '(#t #t ("~u")) (list (files-test:exists? "~/s2") (files-test:exists? "~/to/t2") (files-test:folder-files "~/from")))
  (delete-file (files-test:expand "~/to/t2")))

(test "a name left as it was, and an empty one, are failures and ask nothing"
  (file-operations-test:choose! "~/to/new-x2")
  (answers! "new" "new")
  (check-equal? '(("Rename from (regexp): " "Rename new to: ") ("1 of 1 file failed: Cannot move new-x2 to itself")) (asked-and-said "%"))
  (answers! ".*" "")
  (check-equal? '("1 of 1 file failed: Cannot move new-x2: its new name would be \"\"") (cadr (asked-and-said "%")))
  (answers! ".*" "..")
  (check-equal? '("1 of 1 file failed: Cannot move new-x2: its new name would be \"..\"") (cadr (asked-and-said "%")))
  (check-equal? '("new-x2") (files-test:folder-files "~/to")))

(test "no match says so, and a bad pattern or none is refused in one sentence before the replacement is asked for"
  (files-test:questions)
  (answers! "zz$" "y")
  (check-equal? '("No name matches zz$") (cadr (asked-and-said "%")))
  (answers! "a(" "y")
  (check-equal? '("Bad pattern a(: incomplete input") (file-operations-test:refusal "%"))
  (answers! "" "y")
  (check-equal? '("No pattern given") (file-operations-test:refusal "%"))
  (check-equal? '("Rename from (regexp): " "Rename from (regexp): ") (files-test:questions)))

(test "a replacement that names a group the pattern lacks is refused before any question"
  (answers! "new" "\\1")
  (check-equal? 1 (length (file-operations-test:refusal "%")))
  (check-equal? '("Rename from (regexp): " "Rename new to: ") (files-test:questions)))

(test "C-g at a question renames no more, and after-operation hears of those renamed"
  (files-test:folder! "~/quit")
  (file-operations-test:write! "~/quit/a" "~/quit/b" "~/quit/c")
  (file-operations-test:choose! "~/quit/a" "~/quit/b" "~/quit/c")
  (file-operations-test:take-operations!)
  (answers! "$" ".old")
  (options:set! ask:multiple-choice-reader minibuffer:read-multiple-choice)
  (test-user:press! "%")
  (test-runner:wait-until minibuffer:current-prompt)
  (check-equal? "Rename a to a.old? [y]es, [n]o, [!] all the rest, or [q]uit " (minibuffer:prompt-question (minibuffer:current-prompt)))
  (test-user:press! "y")
  (test-runner:wait-until (lambda () (and (files-test:exists? "~/quit/a.old") (minibuffer:current-prompt))))
  (test-user:press! "C-g")
  (test-runner:wait-for-value '((rename ("~/quit/a" "~/quit/a.old"))) file-operations-test:take-operations!)
  (check-equal? '("a.old" "b" "c") (files-test:folder-files "~/quit")))

(define (paths . names) (map (lambda (name) (string-append "/f/" name)) names))

(test "matching-paths matches the names alone, with isearch's rules for case, anchors at a name's ends, and names of any characters"
  (let ([given (paths "a.log" "log.txt" "B.LOG" "é b.log" "-x.log" "two\nlines.log" "")])
    (check-equal? (paths "a.log" "B.LOG" "é b.log" "-x.log" "two\nlines.log") (file-operations:matching-paths "\\.log\\z" given))
    (check-equal? (paths "B.LOG") (file-operations:matching-paths "LOG" given))
    (check-equal? (paths "log.txt") (file-operations:matching-paths "^log" given))
    (check-equal? '() (file-operations:matching-paths "/f/" given))
    (check-equal? '() (file-operations:matching-paths "a" '()))
    (check-equal? #f (buffers:find " *File Names*"))
    (check-raises error? (file-operations:matching-paths "[" given))))
