#!tuna
(import (tuna) (test) (property) (org-syntax) (test-user) (test-runner) (org) (views) (document) (buffers) (layout) (modes)
        (auto-mode) (hooks) (folding) (editing) (undo) (folding-test) (files) (files-test) (syntax-highlighting) (options) (keys))

(define (view) (layout:selected-view))
(define (buffer) (views:buffer (view)))
(define (text) (document:text (buffers:document (buffer))))
(define (show! s)
  (test-user:show! s #\@)
  (modes:set-major-mode org:mode (buffer))
  (test-user:settle))
(define (press! key) (folding-test:press-command! key))
(define (one-edit key before after)
  (show! before)
  (press! key)
  (check-equal? after (test-user:text #\@))
  (press! "C-/")
  (check-equal? before (test-user:text #\@)))
(define (refuses! key)
  (let ([before (text)])
    (check (pair? (test-runner:reports-during (lambda () (press! key)))))
    (check-equal? before (text))))

(test "task states use file sequences even below point, clear the last state and update parent counts"
  (one-edit "C-c C-t" "* Trip [0/1]\n** PLAN A@\n#+TODO: PLAN(p) | READY\n" "* Trip [1/1]\n** READY A@\n#+TODO: PLAN(p) | READY\n")
  (one-edit "C-c C-t" "* DONE A@\n#+TODO: TODO | DONE\n#+TODO: NEXT | STOP\n" "* A@\n#+TODO: TODO | DONE\n#+TODO: NEXT | STOP\n")
  (show! "* @Plan\n")
  (buffers:with-buffer (buffer) (options:set-local! org:todo-keywords '("WAIT" "GO" "|" "OK")))
  (for-each (lambda (expected) (press! "C-c C-t") (check-equal? expected (test-user:text #\@)))
            '("* WAIT @Plan\n" "* GO @Plan\n" "* OK @Plan\n" "* @Plan\n")))

(test "checkbox counts use direct children, through all levels, without changing another section or a literal"
  (one-edit "C-c C-c"
    "* Pack [/] [%]\n- [ ] Bag [0/2]\n  - [ ] Food [0/1]\n    - [ ] B@read\n  - [ ] Tea =[0/1]=\n* Next [0/2]\n"
    "* Pack [0/1] [0%]\n- [-] Bag [1/2]\n  - [X] Food [1/1]\n    - [X] B@read\n  - [ ] Tea =[0/1]=\n* Next [0/2]\n")
  (show! "- [-] P@\n  - [ ] A\n  - [X] B\n")
  (press! "C-c C-c")
  (check-equal? "- [-] P\n  - [ ] A\n  - [X] B\n" (text))
  (show! "- [x] lowercase@")
  (refuses! "C-c C-c"))

(test "two boxes under the same parent count together in one undo group"
  (show! "* H [0/1]\n- [ ] A [0/2]\n  - [ ] @B\n  - [ ] C\n")
  (views:add-cursor! (view) (- (document:length (buffers:document (buffer))) 3))
  (press! "C-c C-c")
  (check-equal? "* H [1/1]\n- [X] A [2/2]\n  - [X] B\n  - [X] C\n" (text))
  (check-equal? 2 (length (views:cursors (view))))
  (press! "C-/")
  (check-equal? "* H [0/1]\n- [ ] A [0/2]\n  - [ ] B\n  - [ ] C\n" (text)))

(test "a click on the drawn box updates its count even with colours off"
  (show! "@* H [0/1]\n- [ ] map\n")
  (let ([b (buffer)])
    (buffers:with-buffer b (options:set-local! syntax-highlighting:mode #f))
    (test-runner:wait-until (lambda () (pair? (buffers:spans (buffers:layer b org:checkboxes) 1 19))))
    (test-user:settle)
    (test-user:click! (view) 14)
    (check-equal? "* H [1/1]\n- [X] map\n" (text))
    (press! "C-/")
    (check-equal? "* H [0/1]\n- [ ] map\n" (text))))

(test "heading level changes touch only the stars; Shift includes descendants even when levels skip"
  (one-edit "M-<left>" "** @Bird\nbody\n**** Chick\n** Tail" "* @Bird\nbody\n**** Chick\n** Tail")
  (one-edit "M-S-<right>" "** @Bird\nbody\n**** Chick\n** Tail" "*** @Bird\nbody\n***** Chick\n** Tail")
  (one-edit "M-S-<left>" "** @Bird\nbody\n**** Chick\n** Tail" "* @Bird\nbody\n*** Chick\n** Tail")
  (show! "* Top@\n")
  (refuses! "M-<left>")
  (check (eq? editing:previous-line (keys:lookup (test-user:client) "S-<up>")))
  (check (eq? editing:next-line (keys:lookup (test-user:client) "S-<down>"))))

(test "a folded section moves with its child and keeps the cursor's column"
  (show! "* @A\n** Child\nx\n* B\ny\n")
  (press! "TAB")
  (press! "M-<down>")
  (check-equal? "* B\ny\n* @A\n** Child\nx\n" (test-user:text #\@))
  (check-equal? "* B\ny\n* A…\n" (folding-test:drawn (view)))
  (press! "C-/")
  (check-equal? "* A\n** Child\nx\n* B\ny\n" (text)))

(test "one item or its whole subtree changes level; only the lists it joins or leaves are renumbered"
  (one-edit "M-<right>" "1. A\n2. B@\n   1. child\n3. C\n\nText\n\n5. five\n" "1. A\n   1. B@\n   2. child\n2. C\n\nText\n\n5. five\n")
  (one-edit "M-S-<right>" "- A\n- B@\n  body\n  - child\n- C\n" "- A\n  - B@\n    body\n    - child\n- C\n")
  (one-edit "M-<left>" "1. A\n   1. B\n   2. C@\n   3. D\n2. E\n" "1. A\n   1. B\n2. C@\n   1. D\n3. E\n")
  (one-edit "M-S-<left>" "- A\n  - B@\n    - C\n- D\n" "- A\n- B@\n  - C\n- D\n")
  (one-edit "M-<right>" "* H [1/2]\n- [ ] A [0/0]\n- [X] B@\n" "* H [1/1]\n- [X] A [1/1]\n  - [X] B@\n")
  (show! "- A@\n- B\n")
  (refuses! "M-<right>")
  (refuses! "M-<up>"))

(test "an item carries its text, children and folds in each view, with no last newline"
  (show! "- A@\n  - inner\n- B")
  (let ([other (views:make (buffer))])
    (views:set-cursor! (car (views:cursors other)) 18 6)
    (press! "TAB")
    (press! "M-<down>")
    (check-equal? "- B\n- A@\n  - inner" (test-user:text #\@))
    (check-equal? "- B\n- A…" (folding-test:drawn (view)))
    (check-equal? "- B\n- A\n  - inner" (folding-test:drawn other))
    (check-equal? '(4 10) (list (views:point other) (views:mark other)))
    (press! "TAB")
    (check-equal? '() (folding-test:hidden (view)))
    (press! "C-/")
    (check-equal? "- A\n  - inner\n- B" (text))))

(test "entry keys split headings or items, keep tags, and add a sibling after the section"
  (one-edit "M-RET" "* TODO Tr@ip :walk:\nbody\n" "* TODO Tr :walk:\n* ip@\nbody\n")
  (one-edit "M-RET" "@* H\ntext\n" "* @\n* H\ntext\n")
  (one-edit "M-RET" "- [ ] Sand@ wich\n- Two\n" "- [ ] Sand\n- @wich\n- Two\n")
  (one-edit "M-RET" "1. A@\n2. B\n" "1. A\n2. @\n3. B\n")
  (one-edit "M-S-RET" "#+TODO: PLAN | DONE\n* H@" "#+TODO: PLAN | DONE\n* H\n* PLAN @")
  (one-edit "M-S-RET" "* H [1/1]\n- [X] First@\n" "* H [1/2]\n- [X] First\n- [ ] @\n")
  (one-edit "C-RET" "* A\n- it@em\n** B\nbody\n* C\n" "* A\n- item\n** B\nbody\n* @\n* C\n")
  (one-edit "C-RET" "- A@\n- B\n" "- A\n- B\n* @\n"))

(test "inserting in two sections keeps both cursors; overlapping moves leave the file alone"
  (show! "* A@\n* B\n")
  (views:add-cursor! (view) 8)
  (press! "M-S-RET")
  (check-equal? "* A\n* TODO \n* B\n* TODO \n" (text))
  (check-equal? '(12 24) (list-sort < (map views:cursor-point (views:cursors (view)))))
  (press! "C-/")
  (check-equal? "* A\n* B\n" (text))
  (show! "- A@\n- B\n- C\n")
  (views:add-cursor! (view) 8)
  (refuses! "M-<down>"))

(test "read-only buffers refuse edits without leaving a partial change"
  (show! "* H [0/1]\n- [ ] one@\n- two\n")
  (buffers:set-read-only! (buffer) #t)
  (for-each refuses! '("C-c C-c" "C-c C-t" "M-RET" "M-<down>")))

(test "saving one edit preserves CRLF including untouched trailing blanks"
  (files-test:write-text! "~/day.org" "* Plan  \r\n- [ ] x\r\n* Other\r\n")
  (layout:switch-to-buffer (files:visit (files-test:expand "~/day.org")))
  (press! "C-c C-t")
  (files:save-buffer (buffer))
  (check-equal? "* TODO Plan  \r\n- [ ] x\r\n* Other\r\n" (files-test:read-text "~/day.org")))

(test "a folded item keeps its fold even when the two siblings have the same text"
  (show! "- @A\n  child\n- A\n  child\n")
  (press! "TAB")
  (press! "M-<down>")
  (check-equal? "- A\n  child\n- A…\n" (folding-test:drawn (view))))

(test "an insertion on a folded heading or item goes after the hidden contents"
  (show! "* @Parent\n** Child\ntext\n* Other\n")
  (press! "TAB")
  (press! "M-RET")
  (check-equal? "* Parent…\n* \n* Other\n" (folding-test:drawn (view)))
  (check-equal? "* Parent\n** Child\ntext\n* @\n* Other\n" (test-user:text #\@))
  (show! "- P@arent\n  - child\n- Other\n")
  (press! "TAB")
  (press! "M-RET")
  (check-equal? "- Parent…\n- \n- Other\n" (folding-test:drawn (view))))

(test "an item inserted after a folded one keeps the separator that is there, so the list stays one"
  (define (insert key before after)
    (show! before)
    (press! "TAB")
    (press! key)
    (check-equal? after (test-user:text #\@))
    (press! "C-/")
    (check-equal? (document:text (buffers:document (buffer))) (list->string (remv #\@ (string->list before)))))
  (insert "M-RET" "1. A@\n   child\n\n2. B\n\n3. C" "1. A\n   child\n\n2. @\n\n3. B\n\n4. C")
  (insert "M-RET" "- Z\n\n- A@\n  child\n  \n- B\n" "- Z\n\n- A\n  child\n\n- @\n  \n- B\n")
  (insert "M-RET" "- A\n\n- B@\n  child" "- A\n\n- B\n  child\n- @\n\n")
  (insert "M-S-RET" "* H\n- [ ] P [0/3]\n  - [ ] A@\n    child\n\n  - [ ] B\n\n  - [ ] C\n- Tail\n"
    "* H\n- [ ] P [0/4]\n  - [ ] A\n    child\n\n  - [ ] @\n\n  - [ ] B\n\n  - [ ] C\n- Tail\n"))

(test "going back out removes the last child from an old count; the new child enters the heading's count"
  (one-edit "M-<left>" "* H [1/1]\n- [X] A [1/1]\n  - [X] B@\n" "* H [2/2]\n- [X] A [0/0]\n- [X] B@\n")
  (one-edit "M-S-RET" "* H [1/1]\n** DONE B@\n" "* H [1/2]\n** DONE B\n** TODO @\n"))

(test "adding an item honours an explicit counter and widens the continuation under a two-digit marker"
  (test-user:show! "8. [@8] A|\n9. B\n   more\n")
  (modes:set-major-mode org:mode (buffer))
  (press! "M-RET")
  (check-equal? "8. [@8] A\n9. |\n10. B\n    more\n" (test-user:text))
  (press! "C-/")
  (check-equal? "8. [@8] A|\n9. B\n   more\n" (test-user:text)))

(test "two cursors on the same heading move it once and keep their distinct columns"
  (show! "* A@bc\n* Tail\n")
  (views:add-cursor! (view) 6)
  (press! "M-<down>")
  (check-equal? "* Tail\n* Abc\n" (text))
  (check-equal? '(11 13) (list-sort < (map views:cursor-point (views:cursors (view))))))

(test "a single level change cannot leave a folded child behind; Shift moves the whole tree"
  (for-each
    (lambda (before after opened)
      (show! before)
      (press! "TAB")
      (refuses! "M-<right>")
      (press! "M-S-<right>")
      (check-equal? after (test-user:text #\@))
      (press! "TAB")
      (check-equal? opened (folding-test:drawn (view))))
    '("* @A\n** B\nbody\n* C" "- A\n- B@\n  - C\n- D")
    '("** @A\n*** B\nbody\n* C" "- A\n  - B@\n    - C\n- D")
    '("** A\n*** B…\n* C" "- A\n  - B\n    - C\n- D")))

(test "a level change exposes a separated child in another view"
  (for-each
    (lambda (before)
      (show! before)
      (let ([other (views:make (buffer))])
        (views:set-point! other (views:point (view)))
        (folding-test:run-in! other org:cycle)
        (check (pair? (folding-test:hidden other)))
        (press! "M-<right>")
        (check-equal? '() (folding-test:hidden other))))
    '("* @A\n** B\nbody\n* C" "- A\n- B@\n  - C\n- D")))

(test "cursors inside a moved heading do not merge when the old range collapses"
  (show! "* A@bc\n* Tail\n")
  (views:add-cursor! (view) 5)
  (press! "M-<down>")
  (check-equal? '(11 12) (map views:cursor-point (views:cursors (view)))))

(test "a move takes both ends of the other view's region with their text; undo restores the invoking view"
  (show! "** @A\n*** Child\nbody\n** Beta\ntext")
  (let ([other (views:make (buffer))])
    (views:set-cursor! (car (views:cursors other)) 12 26)
    (press! "M-<down>")
    (check-equal? '(25 6) (list (views:point other) (views:mark other)))
    (views:set-point! other 1)
    (press! "C-/")
    (check-equal? 1 (views:point other))
    (check-equal? "** @A\n*** Child\nbody\n** Beta\ntext" (test-user:text #\@))))

(test "an empty item at EOF inserts above, unlike the empty line after an item"
  (one-edit "M-RET" "- [X] @" "- @\n- [X] ")
  (one-edit "M-S-RET" "1. [X] @" "1. [ ] @\n2. [X] ")
  (one-edit "M-RET" "- x\n@" "- x\n- @"))

(test "a refusal to update a hidden count leaves version and point alone"
  (show! "* Top [0/2]\n- [ ] @Alfa\n- [ ] Beta\n* Last")
  (views:narrow! (view) 13 34)
  (let ([version (buffers:version (buffer))] [p (views:point (view))])
    (refuses! "M-S-RET")
    (check-equal? version (buffers:version (buffer)))
    (check-equal? p (views:point (view)))))

(test "M-; keeps a nested item attached to its parent, and refuses a hidden line start"
  (show! "* H\n- [ ] P [0/1]\n  - [ ] c@\n- [ ] T")
  (press! "M-;")
  (check-equal? "* H\n- [ ] P [0/1]\n  # @\n  - [ ] c\n- [ ] T" (test-user:text #\@))
  (press! "C-n")
  (press! "C-c C-c")
  (check-equal? "* H\n- [X] P [1/1]\n  # \n  - [X] c\n- [ ] T" (text))
  (show! "* Hello wo@rld\n* Next")
  (views:narrow! (view) 7 14)
  (refuses! "M-;"))

(test "saving an edited file with no final newline and undoing it retain its exact line endings"
  (for-each
    (lambda (path eol)
      (let* ([tail (string-append "Alpha" eol "*** Deep" eol "** Beta")] [original (string-append "** " tail)])
        (files-test:write-text! path original)
        (layout:switch-to-buffer (files:visit (files-test:expand path)))
        (press! "C-c C-t")
        (files:save-buffer (buffer))
        (check-equal? (string-append "** TODO " tail) (files-test:read-text path))
        (press! "C-/")
        (files:save-buffer (buffer))
        (check-equal? original (files-test:read-text path))))
    '("~/lf.org" "~/crlf.org") '("\n" "\r\n")))

(test "M-; on a sibling uses the previous item's continuation column, without reindenting its text"
  (one-edit "M-;" "1. First\n2. Se@cond\n" "1. First\n   # @\n2. Second\n"))

(test "an explicit final newline setting wins over the Org default"
  (options:set! files:require-final-newline #t)
  (show! "* A@")
  (check (buffers:with-buffer (buffer) (files:require-final-newline)))
  (options:unset! files:require-final-newline))

(test "an insertion that would renumber a hidden sibling refuses before editing"
  (show! "1. A@\n2. B\n")
  (views:narrow! (view) 1 5)
  (let ([version (buffers:version (buffer))])
    (refuses! "M-RET")
    (check-equal? version (buffers:version (buffer)))
    (check-equal? 5 (views:point (view)))))

(test "demoting a parent leaves the enclosing section folded in another view"
  (show! "* Outer\n** @Parent\n*** Child\n* End\n")
  (let ([other (views:make (buffer))])
    (views:set-point! other 1)
    (folding-test:run-in! other org:cycle)
    (press! "M-<right>")
    (check-equal? "* Outer…\n* End\n" (folding-test:drawn other))))

(test "a comment prefix cannot reach a later line outside the view"
  (show! "# @one\n# two\n")
  (views:narrow! (view) 1 6)
  (refuses! "C-u 2 M-;"))

(define (move! key) (list-ref (folding-test:press-all! (list key)) 4))

(test "a subtree moves from its body with children and blank lines, adding a missing final newline; one undo restores point and text"
  (let ([text "* A\nb|ody\n** X\n\n* B\nc"])
    (folding-test:show! text org:mode)
    (check-equal? #f (move! "M-<down>"))
    (check-equal? "* B\nc\n* A\nb|ody\n** X\n\n" (test-user:text))
    (check-equal? #f (move! "C-/"))
    (check-equal? text (test-user:text))))

(test "up crosses the requested siblings, not their parent, and a negative count reverses the move"
  (folding-test:show! "* A\n** B\n** C\n** D|" org:mode)
  (check-equal? #f (move! "C-u 2 M-<up>"))
  (check-equal? "* A\n** D|\n** B\n** C\n" (test-user:text))
  (check-equal? #f (move! "M-- M-<up>"))
  (check-equal? "* A\n** B\n** D|\n** C\n" (test-user:text))
  (check-equal? "Cannot move past superior level" (move! "C-u 2 M-<down>"))
  (check-equal? "* A\n** B\n|** D\n** C\n" (test-user:text)))

(test "a failed move never inserts a newline or makes a child of a sibling"
  (for-each (lambda (text key)
              (let* ([b (folding-test:show! text org:mode)] [version (buffers:version b)])
                (check-equal? "Cannot move past superior level" (move! key))
                (check-equal? version (buffers:version b))
                (check-equal? text (test-user:text))))
            '("* A\n|* B" "* A\n|*** B\n** C" "* A\n*** B\n|** C")
            '("M-<down>" "M-<down>" "M-<up>")))

(test "a move carries both siblings' folds, which show-all can still open"
  (folding-test:show! "|* A\n** Child\nchild\n* B\nb" org:mode)
  (folding-test:press-all! (list "TAB" "C-c C-n" "TAB" "M-<up>"))
  (check-equal? "|* B\nb\n* A\n** Child\nchild\n" (test-user:text))
  (check-equal? "* B…\n* A…\n" (folding-test:drawn (view)))
  (check-equal? #f (move! "C-c @ C-a"))
  (check-equal? '() (folding-test:hidden (view))))

(test "a child stays folded when its parent moves"
  (folding-test:show! "* A\n|** Child\nbody\n* B\n" org:mode)
  (folding-test:press-all! (list "TAB" "C-c C-u" "M-<down>"))
  (check-equal? "* B\n* A\n** Child…\n" (folding-test:drawn (view))))

(test "a move uses point rather than the region and preserves the mark"
  (folding-test:show! "|* A\n* B\n* C\n" org:mode)
  (folding-test:press-all! (list "C-SPC" "C-c C-n" "M-<down>"))
  (check-equal? "* A\n* C\n|* B\n" (test-user:text))
  (check-equal? 1 (views:mark (view))))

(test "disjoint cursor moves form one undo group"
  (let ([text "|* A\n* BB\n* C\n* DD\n"])
    (folding-test:show! text org:mode)
    (views:add-cursor! (view) 10)
    (check-equal? #f (move! "M-<down>"))
    (check-equal? "* BB\n|* A\n* DD\n* C\n" (test-user:text))
    (check-equal? '(6 15) (map views:cursor-point (views:cursors (view))))
    (check-equal? #f (move! "C-/"))
    (check-equal? text (test-user:text))
    (check-equal? '(1 10) (map views:cursor-point (views:cursors (view))))))

(test "two cursors in one section move it once; overlapping moves refuse the whole edit"
  (let ([text "|* A\n* B\n* C\n"])
    (folding-test:show! text org:mode)
    (views:add-cursor! (view) 5)
    (check-equal? "The edits overlap" (move! "M-<down>"))
    (check-equal? text (test-user:text))
    (folding-test:show! text org:mode)
    (views:add-cursor! (view) 3)
    (check-equal? #f (move! "M-<down>"))
    (check-equal? "* B\n|* A\n* C\n" (test-user:text))
    (check-equal? '(5 7) (map views:cursor-point (views:cursors (view))))))

(test "read-only buffers allow motion but refuse an edit"
  (let* ([text "|* A\n* B"] [b (folding-test:show! text org:mode)])
    (buffers:set-read-only! b #t)
    (check-equal? #f (move! "C-c C-n"))
    (check-equal? (string-append (buffers:name b) " is read-only") (move! "M-<up>"))
    (check-equal? "* A\n|* B" (test-user:text))))

(test "a move entered with an edit uses the edited outline"
  (folding-test:show! "* A|\n* B\n" org:mode)
  (folding-test:press-together! "x M-<down>" 2)
  (check-equal? "* B\n* Ax|\n" (test-user:text)))

(test "a zero count goes to the heading without editing; failed moves stop there too"
  (let* ([b (folding-test:show! "* A\n* B\nb|ody" org:mode)] [version (buffers:version b)])
    (check-equal? #f (move! "C-u 0 M-<down>"))
    (check-equal? "* A\n|* B\nbody" (test-user:text))
    (views:set-point! (view) 10)
    (check-equal? "Cannot move past superior level" (move! "M-<down>"))
    (check-equal? "* A\n|* B\nbody" (test-user:text))
    (check-equal? version (buffers:version b)))
  (folding-test:show! "p|re\n* A\n" org:mode)
  (check-equal? "Before first heading" (move! "M-<up>"))
  (check-equal? "|pre\n* A\n" (test-user:text)))

(test "a move preserves fold order, labels, makers and enclosing folds, and opens partial overlaps"
  (show! "* Parent\n** @A\nx\n** Bbb\nyyyy\n* Tail\n")
  (let* ([other (views:make (buffer))] [opened '()] [note (lambda (v f) (set! opened (cons f opened)))])
    (define (data f) (list (views:fold-start f) (views:fold-end f) (views:fold-label f) (views:fold-maker f)))
    (views:fold! other 10 28 "Whole" 'both)
    (views:fold! other 14 18 "Cut" 'partial)
    (views:fold! other 14 16 "One" 'one)
    (views:fold! other 14 16 "Two" '(folding:block . docs))
    (hooks:add! views:fold-opened note)
    (press! "M-<down>")
    (hooks:remove! views:fold-opened note)
    (check-equal? '() opened)
    (check-equal? '((26 28 "Two" (folding:block . docs)) (26 28 "One" one) (10 28 "Whole" both))
                  (map data (views:folds other)))
    (folding:show-kind! other 'docs)
    (check-equal? '("One" "Whole") (map views:fold-label (views:folds other)))))

(test "a move refuses a hidden part of either sibling before editing"
  (for-each
    (lambda (text)
      (show! text)
      (views:narrow! (view) 2 9)
      (let ([version (buffers:version (buffer))] [point (views:point (view))])
        (refuses! "M-<down>")
        (check-equal? version (buffers:version (buffer)))
        (check-equal? point (views:point (view)))))
    '("* @A\n* Beta\n" "- @A\n- Beta\n")))

(test "a second view narrowed inside a moved section does not block the edit"
  (show! "* Parent\n** @A\nx\n** Bbb\nyyyy\n* Tail\n")
  (let ([other (views:make (buffer))])
    (views:narrow! other 10 16)
    (views:set-cursor! (car (views:cursors other)) 12 16)
    (views:set-cursor! (views:add-cursor! other 14) 14 11)
    (press! "M-<down>")
    (check-equal? "* Parent\n** Bbb\nyyyy\n** @A\nx\n* Tail\n" (test-user:text #\@))))

(test "each mark follows its own text even when a cursor collapses during the exchange"
  (show! "* Parent\n** @A\nx\n** Bbb\nyyyy\n* Tail\n")
  (views:set-cursor! (car (views:cursors (view))) 12 23)
  (views:set-cursor! (views:add-cursor! (view) 14) 14 11)
  (press! "M-<down>")
  (check-equal? '((24 16) (26 23))
    (map (lambda (c) (list (views:cursor-point c) (views:cursor-mark c))) (views:cursors (view)))))

(test "a block supplied with a kind and a label moves with its section"
  (show! "@* A\nbegin\nx\nend\n* B\ny\n")
  (buffers:with-buffer (buffer)
    (hooks:add-local! folding:block-sources (lambda (b) (list (folding:make-block 10 16 'docs "Example"))) -20))
  (folding:hide-kind! (view) 'docs)
  (press! "M-<down>")
  (check-equal? '("Example") (map views:fold-label (views:folds (view))))
  (check-equal? "* B\ny\n* A\nbegin…\n" (folding-test:drawn (view)))
  (folding:show-kind! (view) 'docs)
  (check-equal? '() (views:folds (view))))

(test "moving an item twice keeps the blank separators and all three boxes in the parent"
  (show! "* H\n- [ ] P [0/3]\n  - [ ] Amber@\n\n  - [ ] B\n\n  - [ ] C\n- Tail\n")
  (press! "M-<down>")
  (check-equal? "* H\n- [ ] P [0/3]\n  - [ ] B\n\n  - [ ] Amber@\n\n  - [ ] C\n- Tail\n" (test-user:text #\@))
  (press! "M-<down>")
  (press! "C-c C-c")
  (check-equal? "* H\n- [-] P [1/3]\n  - [ ] B\n\n  - [ ] C\n\n  - [X] Amber\n- Tail\n" (text)))

(test "a separator keeps its spaces, its mark and its place between unequal items"
  (show! "- Amber\n   \n- B@\n- C\n")
  (views:set-mark! (view) 10)
  (press! "M-<up>")
  (check-equal? "- B@\n   \n- Amber\n- C\n" (test-user:text #\@))
  (check-equal? 6 (views:mark (view))))

(define (refuses-before-edit! key)
  (let ([version (buffers:version (buffer))] [p (views:point (view))] [folds (views:folds (view))])
    (refuses! key)
    (check-equal? version (buffers:version (buffer)))
    (check-equal? p (views:point (view)))
    (check-equal? folds (views:folds (view)))))

(test "an outdent cannot flatten source or example text"
  (for-each
    (lambda (open close)
      (show! (string-append "* H\n- A\n  - B@\n    " open "\nif ready:\n  use()\n    " close "\n- C\n* D"))
      (refuses-before-edit! "M-<left>"))
    '("#+begin_src python" "#+begin_example") '("#+end_src" "#+end_example")))

(test "one shift preserves relative columns in source, examples and tables"
  (one-edit "M-<left>"
    "- A\n  - B@\n    #+begin_src python\n    if ready:\n      use()\n    #+end_src\n    #+begin_example\n      text\n    #+end_example\n    | a |\n    | b |\n- C\n"
    "- A\n- B@\n  #+begin_src python\n  if ready:\n    use()\n  #+end_src\n  #+begin_example\n    text\n  #+end_example\n  | a |\n  | b |\n- C\n"))

(test "renumbering cannot make a hidden list child a heading or detach an item's text"
  (for-each
    (lambda (body)
      (show! (string-append "* H\n10. A@\n " body "\n11. B\nbody\n* End\n"))
      (press! "TAB")
      (refuses-before-edit! "M-<down>"))
    '("* child" "continuation")))

(test "an undo refits the folded parent before its former child can be edited"
  (show! "* H\n- A\n- [ ] B@\n- C\n")
  (for-each press! '("M-<right>" "C-p" "TAB" "C-/"))
  (check-equal? (text) (folding-test:drawn (view)))
  (press! "C-c C-c")
  (check-equal? "* H\n- A\n- [X] B\n- C\n" (folding-test:drawn (view))))

(test "another view's edit can turn a folded child into a visible sibling"
  (show! "* H\n- A\n  - B@\n- C\n")
  (let ([other (views:make (buffer))])
    (views:set-point! other 6)
    (folding-test:run-in! other org:cycle)
    (check-equal? "* H\n- A…\n- C\n" (folding-test:drawn other))
    (press! "M-<left>")
    (check-equal? "* H\n- A\n- B\n- C\n" (folding-test:drawn other))))

(define (structure s)
  (define found '())
  (let walk ([n (org-parse s)])
    (when (memq (org-kind n) '(headline item))
      (set! found (cons (list (org-kind n) (org-property n 'level) (substring s (org-start n) (org-end n))) found)))
    (vector-for-each walk (org-children n)))
  (reverse found))

(test "a single editing key preserves other headings and item bodies, and undo restores every byte"
  (check-property ([key (element-of '("M-<down>" "M-<up>" "M-<right>" "M-S-<right>" "M-<left>" "M-S-<left>"
                                      "C-c C-c" "C-c C-t" "M-RET" "M-S-RET" "C-RET" "M-;" "TAB" "S-TAB" "RET"))]
                   [gap (element-of '("\n\n" "\n" "\n  \n"))] [last (element-of '("" "\n"))]
                   [word (string-of (char-in #\a #\z) 1 12)] [section? boolean]
                   [body (element-of '(("prose") ("| a | b |") ("#+begin_example" "  code" "#+end_example")
                                       ("#+begin_src python" "if ready:" "  use()" "#+end_src")))])
    (define (item indent marker)
      (apply string-append indent "- [ ] " word marker
             (map (lambda (line) (string-append "\n" indent "  " line)) body)))
    (define (file s) (string-append "* Heading\n" s "\n* Tail\n" word last))
    (define (items a b) (file (string-append a gap b "\n- End")))
    (define (section stars marker) (string-append stars " Task" marker "\n" (item "" "") gap))
    (define (edit before after)
      (show! before)
      (let ([b (buffer)] [bytes (string->utf8 (text))])
        (after-case (lambda () (buffers:kill! b)))
        (check-equal? '() (test-runner:reports-during (lambda () (press! key))))
        (check-equal? (structure after) (structure (text)))
        (check-equal? '() (test-runner:reports-during (lambda () (press! "C-/"))))
        (check-equal? bytes (string->utf8 (text)))))
    (case key
      [("M-<down>")
       (if section?
           (edit (file (string-append (section "**" "@") "** B\n** C"))
                 (file (string-append "** B\n" (section "**" "") "** C")))
           (edit (items (item "" "@") "- B") (items "- B" (item "" ""))))]
      [("M-<up>")
       (if section?
           (edit (file (string-append "** B\n" (section "**" "@") "** C"))
                 (file (string-append (section "**" "") "** B\n** C")))
           (edit (items "- B" (item "" "@")) (items (item "" "") "- B")))]
      [("M-<right>" "M-S-<right>")
       (if section?
           (edit (file (section "**" "@")) (file (section "***" "")))
           (edit (items "- B" (item "" "@")) (items "- B" (item "  " ""))))]
      [("M-<left>" "M-S-<left>")
       (if section?
           (edit (file (section "***" "@")) (file (section "**" "")))
           (edit (items "- B" (item "  " "@")) (items "- B" (item "" ""))))]
      [("C-c C-c") (edit (items "- [ ] B@" (item "" "")) (items "- [X] B" (item "" "")))]
      [("C-c C-t") (edit (file (string-append "** @Task\n" (item "" ""))) (file (string-append "** TODO Task\n" (item "" ""))))]
      [("M-RET") (edit (items "- B@" (item "" "")) (items (if (string=? gap "\n\n") "- B\n\n- " "- B\n- ") (item "" "")))]
      [("M-S-RET") (edit (file (string-append (item "" "") "\n** Task@")) (file (string-append (item "" "") "\n** Task\n** TODO ")))]
      [("C-RET") (edit (file (string-append "** @Task\n" (item "" ""))) (file (string-append "** Task\n" (item "" "") "\n** ")))]
      [("M-;") (edit (file (string-append "bo@dy\n" (item "" ""))) (file (string-append "# \nbody\n" (item "" ""))))]
      [("TAB" "S-TAB")
       (edit (file (string-append (if (string=? key "TAB") "|a@|b|\n" "|a|b@|\n") (item "" "")))
             (file (string-append "| a | b |\n" (item "" ""))))]
      [("RET") (edit (file (string-append "bo@dy\n" (item "" ""))) (file (string-append "bo\ndy\n" (item "" ""))))])))

(test "narrower bullets must not detach a continuation when outdenting"
  (show! "- A\n  10. B@\n    continuation\n- C\n")
  (refuses-before-edit! "M-<left>"))

(test "an outdent must not turn a line of an example into a heading"
  (show! "- A\n  - B@\n    #+begin_example\n  * literal\n    #+end_example\n- C\n")
  (refuses-before-edit! "M-<left>"))

(test "inserting an item cannot renumber an existing child into a heading"
  (show! "* H\n10. A\n * child\n11. B@\n* End\n")
  (refuses-before-edit! "M-RET"))

(test "a raw edit refits a folded item without a command"
  (show! "- A@\n  - B\n- C\n")
  (press! "TAB")
  (check-equal? "- A…\n- C\n" (folding-test:drawn (view)))
  (buffers:replace! (buffer) 5 7 "")
  (test-user:settle)
  (check-equal? "- A\n- B\n- C\n" (folding-test:drawn (view))))
