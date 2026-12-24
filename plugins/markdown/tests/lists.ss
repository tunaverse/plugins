#!tuna
(import (tuna) (test) (markdown) (markdown-test commands))

(test "item after bullet, as markdown-mode"
  (check-equal? '("Before.\n\n- a\n- |\n\nAfter.\n" () none #f)
    (markdown-test/commands:run "Before.\n\n- a|\n\nAfter.\n" "M-RET" '() '())))

(test "item C-c C-j, as markdown-mode"
  (check-equal? '("* a\n* |\n" () none #f)
    (markdown-test/commands:run "* a|\n" "C-c C-j" '() '())))

(test "item in the middle, as markdown-mode"
  (check-equal? '("- a\n- |\n- b\n" () none #f)
    (markdown-test/commands:run "- a|\n- b\n" "M-RET" '() '())))

(test "item at a marker, as markdown-mode"
  (check-equal? '("- \n- |a\n" () none #f)
    (markdown-test/commands:run "- |a\n" "M-RET" '() '())))

(test "item mid text, as markdown-mode"
  (check-equal? '("- ab\n- |cd\n" () none #f)
    (markdown-test/commands:run "- ab|cd\n" "M-RET" '() '())))

(test "item ordered, as markdown-mode"
  (check-equal? '("1. a\n2. |\n2. b\n" () none #f)
    (markdown-test/commands:run "1. a|\n2. b\n" "M-RET" '() (list (cons markdown:renumber-lists #f)))))

(test "item ordered wide, as markdown-mode"
  (check-equal? '("9. a\n10. |\n" () none #f)
    (markdown-test/commands:run "9. a|\n" "M-RET" '() '())))

(test "item ordered no enumeration, as markdown-mode"
  (check-equal? '("1. a\n1. |\n" () none #f)
    (markdown-test/commands:run "1. a|\n" "M-RET" '() (list (cons markdown:ordered-list-enumeration #f)))))

(test "item task, as markdown-mode"
  (check-equal? '("- [x] a\n- [ ] |\n" () none #f)
    (markdown-test/commands:run "- [x] a|\n" "M-RET" '() '())))

(test "item nested, as markdown-mode"
  (check-equal? '("- a\n    - b\n    - |\n" () none #f)
    (markdown-test/commands:run "- a\n    - b|\n" "M-RET" '() '())))

(test "item C-u outdents, as markdown-mode"
  (check-equal? '("- a\n    - b\n- |\n" () none #f)
    (markdown-test/commands:run "- a\n    - b|\n" "C-u M-RET" '() '())))

(test "item C-u C-u indents, as markdown-mode"
  (check-equal? '("- a\n    - |\n" () none #f)
    (markdown-test/commands:run "- a|\n" "C-u C-u M-RET" '() '())))

(test "item C-u C-u ordered, as markdown-mode"
  (check-equal? '("1. a\n    1. |\n" () none #f)
    (markdown-test/commands:run "1. a|\n" "C-u C-u M-RET" '() '())))

(test "item outside a list, as markdown-mode"
  (check-equal? '("Before.\n\ntext\n  * |\n" () none #f)
    (markdown-test/commands:run "Before.\n\ntext|\n" "M-RET" '() '())))

(test "item on a blank line after a list, as markdown-mode"
  (check-equal? '("- a\n\n- |\n" () none #f)
    (markdown-test/commands:run "- a\n\n|\n" "M-RET" '() '())))

(test "item on a blank line before a list, as markdown-mode"
  (check-equal? '("Before.\n\n- |\n\n- a\n" () none #f)
    (markdown-test/commands:run "Before.\n\n|\n\n- a\n" "M-RET" '() '())))

(test "item continuation, as markdown-mode"
  (check-equal? '("- a\n  more\n- |\n" () none #f)
    (markdown-test/commands:run "- a\n  more|\n" "M-RET" '() '())))

(test "RET new item, as markdown-mode"
  (check-equal? '("- a\n- |\n" () none #f)
    (markdown-test/commands:run "- a|\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "RET leaves an empty item, as markdown-mode"
  (check-equal? '("- a\n\n|\n" () none #f)
    (markdown-test/commands:run "- a\n- |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "RET empty task item, as markdown-mode"
  (check-equal? '("- [ ] a\n\n|\n" () none #f)
    (markdown-test/commands:run "- [ ] a\n- [ ] |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "RET out of a list, as markdown-mode"
  (check-equal? '("text\n|\n" () none #f)
    (markdown-test/commands:run "text|\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "renumber, as markdown-mode"
  (check-equal? '("1. a\n2. b\n3. c|\n" () none #f)
    (markdown-test/commands:run "1. a\n1. b\n5. c|\n" "C-c C-c n" '() '())))

(test "renumber nested, as markdown-mode"
  (check-equal? '("1. a\n   1. x\n   2. y\n2. b|\n" () none #f)
    (markdown-test/commands:run "1. a\n   7. x\n   7. y\n3. b|\n" "C-c C-c n" '() '())))

(test "RET on an empty nested item, as markdown-mode"
  (check-equal? '("- a\n\n|\n" () none #f)
    (markdown-test/commands:run "- a\n    - |\n" "RET" '()
      (list (cons markdown:indent-on-enter 'indent-and-new-item) (cons markdown:outdent-empty-item #f)))))

(test "M-RET after an empty nested item, as markdown-mode"
  (check-equal? '("- a\n    - \n    - |\n" () none #f)
    (markdown-test/commands:run "- a\n    - |\n" "M-RET" '() (list (cons markdown:outdent-empty-item #f)))))

(test "C-u C-u M-RET then M-RET, as markdown-mode"
  (check-equal? '("- a\n    - \n    - |\n" () none #f)
    (markdown-test/commands:run "- a|\n" "C-u C-u M-RET M-RET" '() (list (cons markdown:outdent-empty-item #f)))))

(test "M-RET after an empty item nested by two, as markdown-mode"
  (check-equal? '("- a\n  - \n  - |\n" () none #f)
    (markdown-test/commands:run "- a\n  - |\n" "M-RET" '() (list (cons markdown:outdent-empty-item #f)))))

(test "do on an empty nested item, as markdown-mode"
  (check-equal? '("- a\n    - [ ] |\n" () none #f)
    (markdown-test/commands:run "- a\n    - |\n" "C-c C-d" '() '())))

(test "renumber keeps point after the text, as markdown-mode"
  (check-equal? '("1. a\n2. b\n3. c\n4. d\n5. e\n6. f\n7. g\n8. h\n9. i\n10. j|\n" () none #f)
    (markdown-test/commands:run "1. a\n1. b\n1. c\n1. d\n1. e\n1. f\n1. g\n1. h\n1. i\n1. j|\n" "C-c C-c n" '() '())))

(test "renumber narrows a number, as markdown-mode"
  (check-equal? '("1. a\n2. b|\n" () none #f)
    (markdown-test/commands:run "10. a\n10. b|\n" "C-c C-c n" '() '())))

(test "renumbering leaves a line shaped as an item inside a code block in an item, where markdown-mode renumbers it too"
  (check-equal? '("1. a\n\n   ```\n   8. example\n   ```\n2. b|\n" () none #f)
    (markdown-test/commands:run "3. a\n\n   ```\n   8. example\n   ```\n5. b|\n" "C-c C-c n" '() '())))

(test "renumbering leaves a line shaped as an item inside an HTML comment in an item"
  (check-equal? '("1. a\n   <!--\n   8. example\n   -->\n2. b|\n" () none #f)
    (markdown-test/commands:run "1. a\n   <!--\n   8. example\n   -->\n5. b|\n" "C-c C-c n" '() '())))

(test "renumbering leaves a continuation line starting with a minus sign and a number, which is text"
  (check-equal? '("1. Temperatures\n   -12. Noon reading\n2. Evening|\n" () none #f)
    (markdown-test/commands:run "1. Temperatures\n   -12. Noon reading\n5. Evening|\n" "C-c C-c n" '() '())))

;; Org renumbers a list after each of its list commands
;; (org-list-write-struct); markdown-ts-mode's renumbering keeps the first
;; number.
(test "M-RET renumbers the items after the new one"
  (check-equal? '("1. a\n2. |\n3. b\n4. c\n" () none #f)
    (markdown-test/commands:run "1. a|\n2. b\n3. c\n" "M-RET" '() '())))

(test "renumbering keeps the list's first number"
  (check-equal? '("3. a\n4. |\n5. b\n" () none #f)
    (markdown-test/commands:run "3. a|\n4. b\n" "M-RET" '() '())))

(test "renumbering touches only the list the command changed, not another that the user numbered alike"
  (check-equal? '("- p\n  1. x\n  1. y\n- q\n  1. m\n  2. |\n" () none #f)
    (markdown-test/commands:run "- p\n  1. x\n  1. y\n- q\n  1. m|\n" "M-RET" '() '())))

(test "a number that widens moves its item's lines with it, so they stay in the item, as Org moves them"
  (check-equal? '("8. a\n9. |\n10. b\n    - c\n" () none #f)
    (markdown-test/commands:run "8. a|\n9. b\n   - c\n" "M-RET" '() '())))

(test "one undo takes back the new item and the renumbering"
  (check-equal? '("1. a|\n2. b\n" () none #f)
    (markdown-test/commands:run "1. a|\n2. b\n" "M-RET C-/" '() '())))

(test "moving, promoting, demoting and killing items renumber the lists they change"
  (check-equal? '("1. b\n2. a|\n" () none #f) (markdown-test/commands:run "1. a|\n2. b\n" "C-c <down>" '() '()))
  (check-equal? '("1. a\n    1. x\n2. y|\n3. b\n" () none #f)
    (markdown-test/commands:run "1. a\n    1. x\n    2. y|\n2. b\n" "C-c <left>" '() '()))
  ;; A nested list that interrupts a paragraph must start at 1, so the
  ;; demoted 2. b is the text of a, as CommonMark reads it.
  (check-equal? '("1. a\n    2. b|\n2. c\n" () none #f) (markdown-test/commands:run "1. a\n2. b|\n3. c\n" "C-c <right>" '() '()))
  (check-equal? '("1. a\n|\n2. c\n" () "2. b" #f) (markdown-test/commands:run "1. a\n2. b|\n3. c\n" "C-c C-k" '() '())))

(test "with markdown:ordered-list-enumeration off, nothing is renumbered"
  (check-equal? '("1. a\n1. |\n1. b\n" () none #f)
    (markdown-test/commands:run "1. a|\n1. b\n" "M-RET" '() (list (cons markdown:ordered-list-enumeration #f)))))

(test "a new item in a quoted list keeps the quote's marks and the list's numbering"
  (check-equal? '("> - a\n> - |\n" () none #f) (markdown-test/commands:run "> - a|\n" "M-RET" '() '()))
  (check-equal? '("> 1. a\n> 2. b\n> 3. |\n" () none #f) (markdown-test/commands:run "> 1. a\n> 2. b|\n" "M-RET" '() '()))
  (check-equal? '("> - a\n>     - b\n> - |\n" () none #f) (markdown-test/commands:run "> - a\n>     - b|\n" "C-u M-RET" '() '()))
  (check-equal? '("> - a\n>     - |\n" () none #f) (markdown-test/commands:run "> - a|\n" "C-u C-u M-RET" '() '())))

(test "an item after a ) item takes ), as CommonMark allows, and C-c C-c n renumbers ) items, where markdown-mode reads neither"
  (check-equal? '("3) c\n4) |\n" () none #f) (markdown-test/commands:run "3) c|\n" "M-RET" '() '()))
  (check-equal? '("1) a\n2) b|\n" () none #f) (markdown-test/commands:run "1) a\n1) b|\n" "C-c C-c n" '() '())))

(test "RET or M-RET on an empty nested item moves it one level out, as Markdown All in One and CodeMirror do"
  (check-equal? '("- a\n- |\n" () none #f)
    (markdown-test/commands:run "- a\n    - |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item))))
  (check-equal? '("- a\n- |\n" () none #f) (markdown-test/commands:run "- a\n    - |\n" "M-RET" '() '()))
  (check-equal? '("1. a\n2. |\n" () none #f) (markdown-test/commands:run "1. a\n    - |\n" "M-RET" '() '()))
  (check-equal? '("- a\n\n|\n" () none #f)
    (markdown-test/commands:run "- a\n- |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "S-TAB on a list item moves it and its items one level out; elsewhere it cycles the buffer's headings and leaves the text"
  (check-equal? '("- a\n- b|\n  - c\n" () none #f) (markdown-test/commands:run "- a\n    - b|\n      - c\n" "S-TAB" '() '()))
  (check-equal? '("1. a\n2. b|\n" () none #f) (markdown-test/commands:run "1. a\n    1. b|\n" "S-TAB" '() '()))
  (check-equal? '("text|\n" () none #f) (markdown-test/commands:run "text|\n" "S-TAB" '() '())))

;; Org's C-c - on the same text gives the same, but for * after +, which
;; Org skips at a line's start, where it starts a heading.
(test "C-c - cycles the list's marker through markdown:list-marker-cycle, as Org's org-cycle-list-bullet does"
  (check-equal? '("+ a\n+ b|\n  - c\n" () none #f) (markdown-test/commands:run "- a\n- b|\n  - c\n" "C-c -" '() '()))
  (check-equal? '("* a|\n* b\n" () none #f) (markdown-test/commands:run "+ a|\n+ b\n" "C-c -" '() '()))
  (check-equal? '("  1. a|\n  2. b\n" () none #f) (markdown-test/commands:run "  * a|\n  * b\n" "C-c -" '() '()))
  (check-equal? '("1) a|\n2) b\n" () none #f) (markdown-test/commands:run "1. a|\n2. b\n" "C-c -" '() '()))
  (check-equal? '("- a|\n- b\n" () none #f) (markdown-test/commands:run "1) a|\n2) b\n" "C-c -" '() '()))
  (check-equal? '("1. a|\n   - b\n" () none #f) (markdown-test/commands:run "- a|\n  - b\n" "C-c - C-c - C-c -" '() '())))

(test "C-c - makes a line or a region's lines items, or a region's items lines, as Org's org-toggle-item does"
  (check-equal? '("- some text|\n" () none #f) (markdown-test/commands:run "some text|\n" "C-c -" '() '()))
  (check-equal? '("  - some text|\n" () none #f) (markdown-test/commands:run "  some text|\n" "C-c -" '() '()))
  (check-equal? '("- one\n- two\n- three|\n" () none #f) (markdown-test/commands:run "^one\ntwo\nthree|\n" "C-c -" '() '()))
  (check-equal? '("one\ntwo|\n" () none #f) (markdown-test/commands:run "^- one\n- two|\n" "C-c -" '() '())))

(test "C-c C-d with a region gives every task item in it the opposite of the first one's state, as Markdown All in One does"
  (check-equal? '("- [x] a\n- [x] b\n- c|\n" () none #f) (markdown-test/commands:run "^- [ ] a\n- [x] b\n- c|\n" "C-c C-d" '() '()))
  (check-equal? '("- [ ] a\n- [ ] b|\n" () none #f) (markdown-test/commands:run "^- [x] a\n- [ ] b|\n" "C-c C-d" '() '())))

(test "DEL after a bare marker or box removes it while markdown:delete-markup-backward is on, as CodeMirror and Markdown All in One do"
  (let ([on (list (cons markdown:delete-markup-backward #t))])
    (check-equal? '("- |\n" () none #f) (markdown-test/commands:run "- [ ] |\n" "DEL" '() on))
    (check-equal? '("  |\n" () none #f) (markdown-test/commands:run "- |\n" "DEL" '() on))
    (check-equal? '("- a\n- |\n" () none #f) (markdown-test/commands:run "- a\n    - |\n" "DEL" '() on))
    (check-equal? '("1. a\n   |\n" () none #f) (markdown-test/commands:run "1. a\n2. |\n" "DEL" '() on))))

(test "DEL after a bare marker or box deletes a character while markdown:delete-markup-backward is off, as markdown-mode"
  (check-equal? '("-|\n" () none #f) (markdown-test/commands:run "- |\n" "DEL" '() '()))
  (check-equal? '("- [ ]|\n" () none #f) (markdown-test/commands:run "- [ ] |\n" "DEL" '() '())))

(test "C-c - makes a quoted line an item inside the quote"
  (check-equal? '("> - some text|\n" () none #f) (markdown-test/commands:run "> some text|\n" "C-c -" '() '())))

(test "a list keeps its first number when its first item is killed or demoted, and a number written with zeros keeps its width"
  (check-equal? '("|\n3. b\n4. c\n" () "3. a" #f) (markdown-test/commands:run "3. a|\n4. b\n5. c\n" "C-c C-k" '() '()))
  (check-equal? '("    9. a|\n9. b\n" () none #f) (markdown-test/commands:run "9. a|\n10. b\n" "C-c <right>" '() '()))
  (check-equal? '("007. a\n008. |\n009. b\n" () none #f) (markdown-test/commands:run "007. a|\n008. b\n" "M-RET" '() '())))

(test "an empty nested item in a quoted list moves one level out, as one outside a quote does"
  (check-equal? '("> - a\n> - |\n" () none #f) (markdown-test/commands:run "> - a\n>   - |\n" "M-RET" '() '()))
  (check-equal? '("> - a\n> - |\n" () none #f)
    (markdown-test/commands:run "> - a\n>   - |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "markdown:list-marker-cycle sets the markers C-c - steps through and the one it writes"
  (let ([cycle (list (cons markdown:list-marker-cycle '("1." "-")))])
    (check-equal? '("1. a|\n2. b\n" () none #f) (markdown-test/commands:run "+ a|\n+ b\n" "C-c -" '() cycle))
    (check-equal? '("- a|\n- b\n" () none #f) (markdown-test/commands:run "1. a|\n2. b\n" "C-c -" '() cycle))
    (check-equal? '("1. text|\n" () none #f) (markdown-test/commands:run "text|\n" "C-c -" '() cycle))))
