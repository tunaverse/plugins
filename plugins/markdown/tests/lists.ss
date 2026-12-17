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
    (markdown-test/commands:run "1. a|\n2. b\n" "M-RET" '() '())))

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
    (markdown-test/commands:run "- a\n    - |\n" "RET" '() (list (cons markdown:indent-on-enter 'indent-and-new-item)))))

(test "M-RET after an empty nested item, as markdown-mode"
  (check-equal? '("- a\n    - \n    - |\n" () none #f)
    (markdown-test/commands:run "- a\n    - |\n" "M-RET" '() '())))

(test "C-u C-u M-RET then M-RET, as markdown-mode"
  (check-equal? '("- a\n    - \n    - |\n" () none #f)
    (markdown-test/commands:run "- a|\n" "C-u C-u M-RET M-RET" '() '())))

(test "M-RET after an empty item nested by two, as markdown-mode"
  (check-equal? '("- a\n  - \n  - |\n" () none #f)
    (markdown-test/commands:run "- a\n  - |\n" "M-RET" '() '())))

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
