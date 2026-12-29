#!tuna
(import (tuna) (test) (test-user) (test-runner) (org) (folding-test) (outline) (outline-list) (outline-picker)
        (outline-picker-test reading) (breadcrumb) (status-line) (status-line-test) (tables) (keys) (ui)
        (layout) (views) (editing) (modes) (buffers) (document))

(define sample "* A\ntext\n*** B\nb\n**** C\nc\n*** D\nd\n* E\ne\n")
(define b (buffers:make "h.org" sample))
(modes:set-major-mode org:mode b)
(tables:set! status-line:segments breadcrumb:path (status-line:left 40))
(keys:bind! keys:global "C-c o s" outline-list:show)

(test "the outline preserves skipped levels and links the picker, breadcrumb and panel to the same headings"
  (let ([a (car (outline:roots (outline:get b)))])
    (check-equal? '("B" "D") (map outline:entry-name (outline:entry-children a))))
  (outline-picker-test/reading:go! b 1 0)
  (test-user:press! "M-g i")
  (check-equal? '("A" "A/B" "A/B/C" "A/D" "E") (map cadr (outline-picker-test/reading:rows)))
  (outline-picker-test/reading:quit!)
  (outline-picker-test/reading:go! b 6 0)
  (test-user:press! "C-l")
  (test-runner:wait-until (lambda () (equal? "A > B > C" (status-line-test:segment-text (layout:selected-view) breadcrumb:path))))
  (test-user:press! "C-c o s")
  (test-runner:wait-until
    (lambda ()
      (let ([panel (buffers:find "*Outline h.org*")])
        (and panel (exists (lambda (row) (equal? "A/B/C" (ui:tree-row-key row))) (ui:tree-rows panel)))))))

(define (at-start!) (outline-picker-test/reading:go! b 1 0))
(define (press! keys) (folding-test:press-command! keys))
(define (shown) (folding-test:drawn (layout:selected-view)))
(define (line) (document:line (buffers:document b) (views:point (layout:selected-view))))

(test "all five movement keys use visible headings and skip descendants for sibling motion"
  (at-start!)
  (for-each (lambda (key target) (press! key) (check-equal? target (line)))
            '("C-c C-n" "C-c C-f" "C-c C-b" "C-c C-u" "C-c C-n" "C-c C-p") '(3 7 3 1 3 1))
  (press! "TAB")
  (press! "C-c C-n")
  (check-equal? 9 (line))
  (press! "C-c C-p")
  (check-equal? 1 (line))
  (press! "TAB")
  (check-equal? "* A\ntext\n*** B…\n*** D…\n* E\ne\n" (shown))
  (press! "TAB")
  (check-equal? sample (shown)))

(test "S-TAB shows top headings, then every heading, then the text"
  (at-start!)
  (press! "S-TAB")
  (check-equal? "* A…\n* E…\n" (shown))
  (press! "S-TAB")
  (check-equal? "* A…\n*** B…\n**** C…\n*** D…\n* E…\n" (shown))
  (press! "S-TAB")
  (check-equal? sample (shown)))

(test "TAB on the first line folds a drawer, a block after a caption, and an item, and opens each again"
  (for-each
    (lambda (text folded)
      (folding-test:show! text org:mode)
      (let ([before (test-user:text)])
        (press! "TAB")
        (check-equal? folded (shown))
        (press! "TAB")
        (check-equal? before (test-user:text))
        (check-equal? '() (folding-test:hidden (layout:selected-view)))))
    '("* A\n:PROP|ERTIES:\n:KEY: here\n:END:\nout\n" ":A|:\nbody\n:END:\nout\n"
      "#+name: test\n#+be|gin_src scheme\nfoo\n#+end_src\nout\n" "- h|ere\n  - item\n- out\n")
    '("* A\n:PROPERTIES:…\nout\n" ":A:…\nout\n" "#+name: test\n#+begin_src scheme…\nout\n" "- here…\n- out\n")))

(test "a last heading without a newline and the outline after a typed edit"
  (let ([b (folding-test:show! "* A\nbody\n* End|" org:mode)])
    (press! "TAB")
    (check-equal? "* A\nbody\n* End" (shown))
    (test-user:type! "ing")
    (check-equal? '("A" "Ending") (map outline:entry-name (outline:roots (outline:get b))))))

(test "TAB on a one-line child leaves its parent open"
  (folding-test:show! "- parent\n  - ch|ild\n- next\n" org:mode)
  (press! "TAB")
  (check-equal? "- parent\n  - child\n- next\n" (shown)))

(test "TAB in body text uses ordinary indentation and leaves the heading open"
  (folding-test:show! "* A\n    above\n|body\n" org:mode)
  (press! "TAB")
  (check-equal? "* A\n    above\n    |body\n" (test-user:text)))

(test "S-TAB on drawers, items, blocks and prose always cycles the whole outline"
  (for-each
    (lambda (body)
      (folding-test:show! (string-append "* H\n" body "\n** Child\ntext\n* Tail\n") org:mode)
      (press! "S-TAB")
      (check-equal? "* H…\n* Tail\n" (shown)))
    '(":D|:\ninside\n:END:" "- i|tem\n  body" "#+beg|in_example\nwords\n#+end_example" "p|rose")))

(define (motion before keys after error)
  (folding-test:show! before org:mode)
  (let ([result (folding-test:press-all! (list keys))])
    (check-equal? (list after error) (list (test-user:text) (list-ref result 4)))))

(test "visible headings skip the current line and the view's hidden children in either direction"
  (folding-test:show! "* |A\n** B\nb\n* C\nc" org:mode)
  (press! "TAB")
  (press! "C-c C-n")
  (check-equal? "* A\n** B\nb\n|* C\nc" (test-user:text))
  (folding-test:press-command! "C-c C-p")
  (check-equal? "|* A\n** B\nb\n* C\nc" (test-user:text))
  (check-equal? "* A…\n* C\nc" (folding-test:drawn (folding-test:view)))
  (motion "* A\na|\n* B" "C-c C-p" "|* A\na\n* B" #f))

(test "visible motion reverses with a negative count, goes to line end with zero and stops silently at the buffer edges"
  (motion "|* A\n** B\n* C" "C-u 2 C-c C-n" "* A\n** B\n|* C" #f)
  (motion "* A\n** B\n|* C" "M-- C-c C-n" "* A\n|** B\n* C" #f)
  (motion "|* A\n** B\n* C" "M-- C-c C-p" "* A\n|** B\n* C" #f)
  (motion "* |A\n** B" "C-u 0 C-c C-p" "* A|\n** B" #f)
  (motion "* A\n|** B" "C-c C-n" "* A\n** B|" #f)
  (motion "|* A\n** B" "C-c C-p" "|* A\n** B" #f))

(test "sibling motion skips descendants and stops with an error at its parent's edge, even part way through a count"
  (motion "* A\n** X\nb|ody\n*** Y\n** Z\n* B" "C-u 2 C-c C-f"
          "* A\n** X\nbody\n*** Y\n|** Z\n* B" "No following same-level heading")
  (motion "* A\n** X\n*** Y\n** |Z\n* B" "C-c C-b" "* A\n|** X\n*** Y\n** Z\n* B" #f)
  (motion "* A\n** |X\n* B" "C-c C-b" "* A\n|** X\n* B" "No previous same-level heading")
  (motion "* A\n* B\nb|ody" "M-- C-c C-b" "* A\n|* B\nbody" #f)
  (motion "* A\n*** |B\n** C" "C-c C-f" "* A\n|*** B\n** C" "No following same-level heading"))

(test "up follows the tree, counting parents rather than skipped levels"
  (motion "* A\n*** B\nx|y" "C-c C-u" "|* A\n*** B\nxy" #f)
  (motion "* A\n** B\n**** |C" "C-u 4 C-c C-u" "|* A\n** B\n**** C" #f)
  (motion "* A\n** B\nx|y" "C-u 0 C-c C-u" "* A\n|** B\nxy" #f)
  (motion "* A\nb|ody" "C-c C-u" "|* A\nbody" "Already at top level of the outline"))

(test "without a heading visible motion reaches the bounds but relatives require a heading"
  (folding-test:show! "n|one" org:mode)
  (folding-test:press-command! "C-c C-n")
  (check-equal? "none|" (test-user:text))
  (check-equal? "Before first heading" (list-ref (folding-test:press-all! (list "C-c C-u")) 4))
  (check-equal? "|none" (test-user:text))
  (motion "pr|e\n* A" "C-c C-f" "|pre\n* A" "Before first heading"))

(test "motion extends the region and moves every cursor, merging cursors that meet"
  (folding-test:show! "* |A\n* B\n* C" org:mode)
  (let* ([v (folding-test:view)] [p (views:point v)])
    (views:add-cursor! v (+ p 4))
    (folding-test:press-all! (list "C-SPC" "C-c C-n"))
    (check-equal? '(5 9) (map views:cursor-point (views:cursors v)))
    (check-equal? (list p (+ p 4)) (map views:cursor-mark (views:cursors v)))
    (folding-test:press-command! "C-u 3 C-c C-n")
    (check-equal? 1 (length (views:cursors v)))))

(test "TAB at an empty heading exposes a sibling promoted by a raw edit in another view"
  (let* ([b (folding-test:show! "* |A\n** Child\ntext\n* B\nbody\n" org:mode)] [other (views:make b)])
    (press! "TAB")
    (check-equal? "* A…\n* B\nbody\n" (shown))
    (views:with-view other (buffers:replace! b 5 6 ""))
    (press! "TAB")
    (check-equal? "* A\n* Child\ntext\n* B\nbody\n" (shown))))

(test "cycling a heading leaves its drawer, block and list folds independent"
  (folding-test:show! "* |A\n:NOTES:\nbody\n:END:\n#+begin_example\nx\n#+end_example\n- item\n  - child\n* B\n" org:mode)
  (let* ([v (layout:selected-view)] [doc (buffers:document (views:buffer v))])
    (for-each (lambda (n) (views:set-point! v (document:line-start doc n)) (press! "TAB")) '(2 5 8))
    (views:set-point! v 1)
    (press! "TAB")
    (check-equal? "* A…\n* B\n" (shown))
    (press! "TAB")
    (check-equal? "* A\n:NOTES:…\n#+begin_example…\n- item…\n* B\n" (shown))))

(test "Show all opens drawers, blocks, list items and other folds in this view alone"
  (let* ([b (folding-test:show! "* |A\n:NOTE:\nbody\n:END:\n#+begin_example\nx\n#+end_example\n- item\n  - child\n* B\n" org:mode)]
         [v (layout:selected-view)] [other (views:make b)] [doc (buffers:document b)])
    (for-each (lambda (n) (views:set-point! v (document:line-start doc n)) (press! "TAB")) '(2 5 8))
    (views:fold! v 7 9 "extra" 'other)
    (views:fold! other 7 9)
    (views:set-point! v 1)
    (check-equal? 4 (length (views:folds v)))
    (for-each press! '("S-TAB" "S-TAB" "S-TAB"))
    (check-equal? '() (views:folds v))
    (check-equal? 1 (length (views:folds other)))))
