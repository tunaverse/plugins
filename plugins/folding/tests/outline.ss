#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (layout) (modes) (folding) (folding-test))

(test "cycle once, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n* B\nb\n" '((7 . 35)) 6 '("Hide all") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x c"))))

(test "cycle twice, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n** A2…\n* B\nb\n" '((7 . 9) (15 . 27) (33 . 35)) 6 '("Hide all" "Only headings") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x c" "C-c x c"))))

(test "cycle thrice, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" '() 6 '("Hide all" "Only headings" "Show all") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x c" "C-c x c" "C-c x c"))))

(test "cycle a leaf, as outline-minor-mode"
  (check-equal? (list "* A\na\n* B\nb\n" '() 8 '("Hide all" "Show all") #f)
    (folding-test:run "* A\na\n* |B\nb\n" (list "C-c x c" "C-c x c"))))

(test "cycle an empty entry, as outline-minor-mode"
  (check-equal? (list "* A\n* B\nb\n" '() 2 '("Hide all" "Hide all") #f)
    (folding-test:run "* |A\n* B\nb\n" (list "C-c x c" "C-c x c"))))

(test "cycle before the first heading, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n" '() 1 '() #f)
    (folding-test:run "p|re\n* A\na\n" (list "C-c x c"))))

(test "cycle with no heading, as outline-minor-mode"
  (check-equal? (list "text\n" '() 2 '() #f)
    (folding-test:run "te|xt\n" (list "C-c x c"))))

(test "cycle-buffer once, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n* B…\n" '((7 . 35) (39 . 41)) 6 '("Top level headings") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x b"))))

(test "cycle-buffer twice, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n*** A11…\n** A2…\n* B…\n" '((7 . 9) (15 . 17) (25 . 27) (33 . 35) (39 . 41)) 6 '("Top level headings" "All headings") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x b" "C-c x b"))))

(test "cycle-buffer thrice, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" '() 6 '("Top level headings" "All headings" "Show all") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c x b" "C-c x b" "C-c x b"))))

(test "cycle-buffer level 2, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n** A2…\n* B…\n" '((7 . 9) (15 . 27) (33 . 35) (39 . 41)) 6 '("All headings up to level 2") #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-u 2 C-c x b"))))

(test "cycle-buffer with no heading, as outline-minor-mode"
  (check-equal? (list "text\n" '() 2 '("All headings" "Show all") #f)
    (folding-test:run "te|xt\n" (list "C-c x b" "C-c x b"))))

(test "C-c @ C-d, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n* B\nb\n" '((7 . 35)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d"))))

(test "C-c @ C-d from the body, as outline-minor-mode, where Emacs leaves point in the hidden text"
  (check-equal? (list "pre\n* A…\n* B\nb\n" '((7 . 18)) 4 '() #f)
    (folding-test:run "pre\n* A\na|a\n** A1\nx\n* B\nb\n" (list "C-c @ C-d"))))

(test "C-c @ C-d at a second sibling, as outline-minor-mode"
  (check-equal? (list "* A\na\n* B…\n* C\n" '((9 . 11)) 6 '() #f)
    (folding-test:run "* A\na\n|* B\nb\n* C\n" (list "C-c @ C-d"))))

(test "C-c @ C-d before the first heading, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n" '() 1 '() "Before first heading")
    (folding-test:run "p|re\n* A\na\n" (list "C-c @ C-d"))))

(test "C-c @ C-d then C-c @ C-s, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" '() 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-c @ C-s"))))

(test "C-c @ C-d then C-c @ C-i, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n** A2…\n* B\nb\n" '((7 . 9) (15 . 27) (33 . 35)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-c @ C-i"))))

(test "C-c @ C-d then C-u 2 C-c @ C-i, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n*** A11…\n** A2…\n* B\nb\n" '((7 . 9) (15 . 17) (25 . 27) (33 . 35)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-u 2 C-c @ C-i"))))

(test "C-c @ TAB is C-c @ C-i, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n** A2…\n* B\nb\n" '((7 . 9) (15 . 27) (33 . 35)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-c @ TAB"))))

(test "C-c @ C-t, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n*** A11…\n** A2…\n* B…\n" '((7 . 9) (15 . 17) (25 . 27) (33 . 35) (39 . 41)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-t"))))

(test "C-c @ C-d then C-c @ C-t, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n* B…\n" '((7 . 35) (39 . 41)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-c @ C-t"))))

(test "C-c @ C-q on a level 1 heading, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n* B…\n" '((7 . 35) (39 . 41)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-q"))))

(test "C-c @ C-q on a level 2 heading, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n* B…\n" '((7 . 9) (15 . 27) (31 . 33)) 13 '() #f)
    (folding-test:run "pre\n* A\na\n** |A1\nx\n*** A11\ny\n* B\nb\n" (list "C-c @ C-q"))))

(test "C-c @ C-q from a body under a level 2 heading, as outline-minor-mode, where Emacs leaves point in the hidden text"
  (check-equal? (list "pre\n* A…\n* B…\n" '((7 . 27) (31 . 33)) 4 '() #f)
    (folding-test:run "pre\n* A\na\n** A1\n|x\n*** A11\ny\n* B\nb\n" (list "C-c @ C-q"))))

(test "C-u 2 C-c @ C-q, as outline-minor-mode"
  (check-equal? (list "pre\n* A…\n** A1…\n** A2…\n* B…\n" '((7 . 9) (15 . 27) (33 . 35) (39 . 41)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-u 2 C-c @ C-q"))))

(test "C-u 0 C-c @ C-q, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" '() 6 '() "Must keep at least one level of headers")
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-u 0 C-c @ C-q"))))

(test "C-c @ C-t then C-c @ C-a, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" '() 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-t" "C-c @ C-a"))))

(test "show-entry on a folded entry, as outline-minor-mode"
  (check-equal? (list "pre\n* A\na…\n* B\nb\n" '((9 . 35)) 6 '() #f)
    (folding-test:run "pre\n* |A\na\n** A1\nx\n*** A11\ny\n** A2\nz\n* B\nb\n" (list "C-c @ C-d" "C-c x e"))))

(test "an entry command in a buffer no outline source answers raises Before first heading"
  (folding-test:show! "te|xt\n" modes:fundamental)
  (check-equal? (list "text\n" '() 2 '() "Before first heading")
    (folding-test:press-all! (list "C-c @ C-d"))))
