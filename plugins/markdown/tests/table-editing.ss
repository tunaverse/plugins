#!tuna
(import (tuna) (test) (test-runner) (test-user) (options) (buffers) (document) (views) (layout) (keys) (tables)
        (minibuffer) (kill-ring) (commands) (syntax-highlighting) (markdown) (markdown-test commands) (markdown-test source))

(define (view) (layout:selected-view))

(define (text-of b)
  (let ([doc (buffers:document b)]) (document:text doc 1 (- (document:length doc) 1))))

(define (run text keys . answers) (markdown-test/commands:run text keys answers '() #\@))

(define (run-editing-at-prompt text keys edit! . answers)
  (let ([b (markdown-test/commands:show! text #\@)])
    (for-each test-user:press! (keys:sequence-keys keys))
    (edit! b)
    (for-each
      (lambda (answer)
        (let ([p (minibuffer:current-prompt)])
          (if (char? answer)
              (test-user:press! (string answer))
              (begin (minibuffer:set-input! p answer) (test-user:press! "RET")))
          (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt)))))))
      answers)
    (markdown-test/source:settled b)
    (test-user:settle)
    (text-of b)))

(test "every markdown-mode table key is bound to its command"
  (for-each
    (lambda (binding)
      (check-equal? binding (cons (car binding) (tables:ref markdown:keymap (car binding) #f))))
    (list (cons "S-TAB" markdown:shifttab) (cons "C-c S-<up>" markdown:table-delete-row)
          (cons "C-c S-<down>" markdown:table-insert-row) (cons "C-c S-<left>" markdown:table-delete-column)
          (cons "C-c S-<right>" markdown:table-insert-column)))
  (for-each
    (lambda (binding)
      (check-equal? binding (cons (car binding) (tables:ref markdown:command-keymap (car binding) #f))))
    (list (cons "^" markdown:table-sort-lines) (cons "|" markdown:table-convert-region) (cons "t" markdown:table-transpose)))
  (check (eq? markdown:insert-table (tables:ref markdown:style-keymap "t" #f))))

(test "an emoji ZWJ sequence is one cluster of two columns, where markdown-mode under emacs --batch, which composes no emoji, counts two columns for each emoji in it"
  (check-equal? '("| \x1F468;\x200D;\x1F469;\x200D;\x1F467; | b |\n|----|---|\n| @c  | d |\n" () none #f)
    (run "| \x1F468;\x200D;\x1F469;\x200D;\x1F467; | b |\n|---|---|\n| c@ | d |\n" "C-c C-d")))

(test "a last cell of one character with no closing pipe is kept, where markdown-mode's align drops it"
  (check-equal? '("| a | b |\n|---|---|\n| @c | d |\n" () none #f)
    (run "| a | b\n|---|---|\n| c@ | d |\n" "C-c C-d")))

(test "cells split alike in every command: a pipe in a code span is in its cell for motion and transposing too, where markdown-mode's motion and transpose split there"
  (check-equal? '("| @`a|b` | c |\n|-------|---|\n| d     | e |\n" () none #f)
    (run "| `a|b` | c@ |\n|---|---|\n| d | e |\n" "S-TAB"))
  (check-equal? '("| `a|b` | @d |\n| c     | e |\n" () none #f)
    (run "| `a|b` | c |\n|---|---|\n| d@ | e |\n" "C-c C-c t")))

(test "TAB in a row's last cell of an indented table goes to the next row, where markdown-mode adds a row without the indentation"
  (check-equal? '("  | a | b |\n  |---|---|\n  | @c | d |\n" () none #f)
    (run "  | a | b@ |\n  |---|---|\n  | c | d |\n" "TAB")))

(test "C-c C-s t after text breaks the line and puts the delimiter row under the table's first row, where markdown-mode puts it under the text and raises"
  (check-equal? '("ab\n  | @  |   |   |\n  |--:|--:|--:|\n  |   |   |   |\n\n" ("" "" "") none #f)
    (run "ab@\n" "C-c C-s t" "2" "3" "r")))

(test "C-u C-u C-u C-c C-c | splits at a regexp, in Tuna's regexp syntax"
  (check-equal? '("| @a | b  |\n| c | dd |\n" ("") none #f)
    (run "^a;b\nc;dd\n@" "C-u C-u C-u C-c C-c |" "[;]")))

(test "a pipe line in front matter is no table"
  (check-equal? '("---\n| a |b@\n---\n" () none "Not at a table")
    (run "---\n| a |b@\n---\n" "C-c S-<up>")))

(test "an edit replaces only the rows that change, so a cursor in another row keeps its place"
  (let ([b (markdown-test/commands:show! "| aa | b |\n|----|---|\n| c | d@ |\n| ee | f |\n" #\@)])
    (views:add-cursor! (view) (+ 1 (string-length "| aa | b |\n|----|---|\n| c | d |\n| ee | ")))
    (test-user:press! "C-c C-d")
    (check-equal? "| aa | b |\n|----|---|\n| c  | d |\n| ee | f |\n" (text-of b))
    (check-equal? (+ 1 (string-length "| aa | b |\n|----|---|\n| c  | d |\n| ee | "))
                  (views:cursor-point (cadr (views:cursors (view)))))))

(test "a table command edits only the table at point, whatever other cursors there are"
  (let ([b (markdown-test/commands:show! "| a | bb |\n|-|-|\n| c@ | d |\n\n| e | ff |\n|-|-|\n| g | h |\n" #\@)])
    (views:add-cursor! (view) (+ 1 (string-length "| a | bb |\n|-|-|\n| c | d |\n\n| e | ff |\n|-|-|\n| g")))
    (test-user:press! "TAB")
    (check-equal? "| a | bb |\n|---|----|\n| c | d  |\n\n| e | ff |\n|-|-|\n| g | h |\n"
                  (text-of b))))

(test "one undo takes back a table command"
  (markdown-test/commands:show! "| a | bb |\n|-|-|\n| c@ | d |\n" #\@)
  (test-user:press! "TAB")
  (check-equal? "| a | bb |\n|---|----|\n| c | @d  |\n" (test-user:text #\@))
  (test-user:press! "C-/")
  (check-equal? "| a | bb |\n|-|-|\n| c | d |\n" (list->string (remv #\@ (string->list (test-user:text #\@))))))

(test "keys typed while TAB waits for the parse run after it, in order"
  (markdown-test/commands:show! "| a | bb |\n|---|---|\n| c@ | d |\n" #\@)
  (test-user:press-together! "TAB x")
  (test-runner:wait-until (lambda () (equal? "| a | bb |\n|---|----|\n| c | x@d  |\n" (test-user:text #\@)))))

(test "an edit made while C-c C-c | asks for the regexp moves the region it converts"
  (check-equal? "zzx\n| a | b  |\n| c | dd |\n"
    (run-editing-at-prompt "x\n^a;b\nc;dd\n@" "C-u C-u C-u C-c C-c |" (lambda (b) (buffers:replace! b 1 1 "zz")) "[;]")))

(test "an edit made while C-c C-c ^ asks for the sort type moves the table it sorts"
  (let ([before (string-append "x" (make-string 30 #\newline))])
    (check-equal? (string-append before "| a | b |\n|---|---|\n| b | 1 |\n| z | 2 |\n")
      (run-editing-at-prompt "| a | b |\n|---|---|\n| z@ | 2 |\n| b | 1 |\n" "C-c C-c ^"
        (lambda (b) (buffers:replace! b 1 1 before)) #\a))))

(test "a column of 0 to sort by is an error of the answer, where markdown-mode raises reading before the buffer"
  (check-equal? '("| a | b |\n|---|---|\n@| z | 2 |\n| b | 1 |\n" ("") none "Column numbers start at 1")
    (run "| a | b |\n|---|---|\n@| z | 2 |\n| b | 1 |\n" "C-c C-c ^" "0")))

(test "the column to sort by is point's once the sort type is answered"
  (check-equal? "| a | y |\n| 0 | b | x |\n"
    (run-editing-at-prompt "| b | x@ |\n| a | y |\n" "C-c C-c ^" (lambda (b) (buffers:replace! b 1 1 "| 0 ")) #\a)))

(test "a region reaching past the table sorts the table's rows in it, where markdown-mode raises and sorts nothing"
  (check-equal? '("x\n@| a | 2 |\n| b | 1 |\n" ("") none #f)
    (run "^x\n| b | 1 |\n| a@ | 2 |\n" "C-c C-c ^" #\a)))

(test "a deleted row is one kill whatever the cursors, so a yank at one cursor gets no blank line for each other"
  (let ([b (markdown-test/commands:show! "| a |\n|---|\n| b@ |\n| c |\n\ntext\n" #\@)])
    (views:add-cursor! (view) (+ 1 (string-length "| a |\n|---|\n| b |\n| c |\n\nte")))
    (test-user:press! "C-c S-<up>")
    (check-equal? "| a |\n|---|\n| c |\n\ntext\n" (text-of b))
    (check-equal? 1 (length (kill-ring:current)))
    (check-equal? "| b |\n" (kill-ring:text (kill-ring:current)))))

(test "a pipe in a code span is in its cell for inserting a column and for RET, where markdown-mode's commands but align split there"
  (check-equal? '("| `a|b` |   | c |\n|-------|---|---|\n| d     | @  | e |\n" () none #f)
    (run "| `a|b` | c |\n|---|---|\n| d | e@ |\n" "C-c S-<right>"))
  (check-equal? '("| `a|b` | c |\n|       | @  |\n|-------|---|\n| d     | e |\n" () none #f)
    (run "| `a|b` | c@ |\n|---|---|\n| d | e |\n" "RET")))

(test "RET on a last row with no line break adds a row, where markdown-mode stays on the row"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n| @  |   |\n" () none #f)
    (run "| a | b |\n|---|---|\n| c@ | d |" "RET")))

(test "C-c <down> onto a last row with no line break swaps the rows, where markdown-mode joins them on one line"
  (check-equal? '("| a | b |\n|---|---|\n| c | d |\n| b@ | 1 |" () none #f)
    (run "| a | b |\n|---|---|\n| b@ | 1 |\n| c | d |" "C-c <down>")))

(define %edited #f)

(commands:define-command (insert-zz-at-start)
  "Inserts zz at the start of the buffer under test, as a command run while a prompt is open would edit it."
  (buffers:replace! %edited 1 1 "zz"))

(test "a command run while C-c C-c | asks for the regexp clears the mark, and the region marked before is converted"
  (check-equal? "zzx\n| a | b  |\n| c | dd |\n"
    (run-editing-at-prompt "x\n^a;b\nc;dd\n@" "C-u C-u C-u C-c C-c |"
      (lambda (b) (set! %edited b) (commands:run insert-zz-at-start)) "[;]")))

(test "a changed last row keeps having no line break after it, where markdown-mode's align adds one"
  (check-equal? '("| aaa |\n| @b   |" () none #f) (run "| aaa |\n| b@ |" "C-c C-d")))

(test "a tab in a cell counts as one column, where markdown-mode counts tab-width columns"
  (check-equal? '("| a\tb | c |\n|-----|---|\n| @d   | e |\n" () none #f)
    (run "| a\tb | c |\n|---|---|\n| d@ | e |\n" "C-c C-d")))

(test "TAB reads point's line again after waiting for the parse, so a task's edit meanwhile decides the branch"
  (let* ([b (markdown-test/commands:show! "| a | b |\n|---|---|\n| c@ | d |\n" #\@)] [typed (buffers:version b)] [armed #t]
         [edit-first (lambda (ended)
                       (when (and armed (> (buffers:version b) typed)
                                  (eqv? (syntax-highlighting:data-version b) (buffers:version b)))
                         (set! armed #f)
                         (spawn-task (lambda (restore) (buffers:replace! b 21 21 "q"))))
                       (ended))])
    (advice-add! batch-ended edit-first)
    (let ([reports (test-runner:reports-during (lambda () (test-user:press-together! "x TAB")))])
      (test-runner:wait-until (lambda () (not armed)))
      (markdown-test/source:settled b)
      (test-user:settle)
      (markdown-test/source:settled b)
      (advice-remove! batch-ended edit-first)
      (check-equal? '() (map condition-message reports))
      (check-equal? "| a | b |\n|---|---|\n    q| cx@ | d |\n" (test-user:text #\@)))))

(test "<kbd> tags leave an alphabetic sort key with no-html-spans in markdown:dialect, as markdown-mode's pattern takes them"
  (check-equal? '("| x |\n|---|\n@| l |\n| <kbd>m</kbd> |\n" ("") none #f)
    (markdown-test/commands:run "| x |\n|---|\n| <kbd>m</kbd> |\n| l@ |\n" "C-c C-c ^" (list #\a)
      (list (cons markdown:dialect (cons 'no-html-spans (markdown:dialect)))) #\@)))

(test "markup in a table inside an HTML block stays in an alphabetic sort key, where markdown-mode hides it, since the parse reads the block as HTML"
  (check-equal? '("<div>\n| x |\n|---|\n@| **b** |\n| a |\n</div>\n" ("") none #f)
    (run "<div>\n| x |\n|---|\n| **b** |\n| a@ |\n</div>\n" "C-c C-c ^" #\a)))

(test "a count below 0 for C-c C-s t is an error of the answer, and nothing is inserted"
  (check-equal? '("@\n" ("" "" "") none "The number of rows must be a whole number, 0 or more")
    (run "@\n" "C-c C-s t" "-1" "2" "")))

(test "C-c C-c | refuses when its view shows another buffer once the separator is given, and changes neither buffer"
  (let* ([other (markdown-test/source:markdown-buffer "other.md" "|x|y|\n")]
         [b (markdown-test/commands:show! "^a;b@\n" #\@)] [v (view)]
         [reported (test-runner:reports-during
                     (lambda ()
                       (for-each test-user:press! (keys:sequence-keys "C-u C-u C-u C-c C-c |"))
                       (views:set-buffer! v other)
                       (let ([p (minibuffer:current-prompt)])
                         (minibuffer:set-input! p ";")
                         (test-user:press! "RET")
                         (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt))))))
                       (test-user:settle)))])
    (check-equal? '("The view no longer shows the buffer the command was given") (map condition-message reported))
    (check-equal? "a;b\n" (text-of b))
    (check-equal? "|x|y|\n" (text-of other))
    (views:set-buffer! v b)))

(test "C-c C-s t refuses when its view shows another buffer once its questions are answered, and changes neither buffer"
  (let* ([other (markdown-test/source:markdown-buffer "other.md" "x\n")]
         [b (markdown-test/commands:show! "a@\n" #\@)] [v (view)]
         [reported (test-runner:reports-during
                     (lambda ()
                       (for-each test-user:press! (keys:sequence-keys "C-c C-s t"))
                       (views:set-buffer! v other)
                       (for-each
                         (lambda (answer)
                           (let ([p (minibuffer:current-prompt)])
                             (minibuffer:set-input! p answer)
                             (test-user:press! "RET")
                             (test-runner:wait-until (lambda () (not (eq? p (minibuffer:current-prompt)))))))
                         '("2" "2" ""))
                       (test-user:settle)))])
    (check-equal? '("The view no longer shows the buffer the command was given") (map condition-message reported))
    (check-equal? "a\n" (text-of b))
    (check-equal? "x\n" (text-of other))
    (views:set-buffer! v b)))

(test "a row command run just after markdown:front-matter is turned on reads the text as front matter, though no edit came between"
  (let ([b (markdown-test/commands:show! "---\n| a@ |\n---\n" #\@)])
    (buffers:with-buffer b (options:set-local! markdown:front-matter #f))
    (test-runner:wait-until (lambda () (member '("| a |" markup.heading.2) (markdown-test/source:faces b))))
    (test-user:settle)
    ;; The option changes no version, so settled returns before the parse
    ;; the command waits for; the command's report marks its end.
    (let ([reported (test-runner:reports-during
                      (lambda ()
                        (test-user:press-together! "C-c S-<up>")
                        (buffers:with-buffer b (options:set-local! markdown:front-matter #t))
                        (markdown-test/source:settled b)
                        (test-user:settle))
                      1)])
      (check-equal? '("Not at a table") (map condition-message reported))
      (check-equal? "---\n| a |\n---\n" (text-of b)))))

(test "an alphabetic sort leaves markup out of the keys with the colours off too"
  (let ([b (markdown-test/commands:show! "| **b** |\n| a@ |\n| c |\n" #\@)])
    (buffers:with-buffer b (options:set-local! syntax-highlighting:mode #f))
    (test-user:settle)
    (check-equal? '() (markdown-test/source:spans b syntax-highlighting:faces))
    (test-user:press! "C-c C-c ^")
    (test-user:press! "a")
    (markdown-test/source:settled b)
    (check-equal? "| a |\n| **b** |\n| c |\n" (text-of b))))

(test "keys typed with an edit before TAB, so TAB waits for the parse, run after it, in order"
  (markdown-test/commands:show! "| a | bb |\n|---|---|\n| c@ | d |\n" #\@)
  (test-user:press-together! "y TAB x")
  (test-runner:wait-until (lambda () (equal? "| a  | bb |\n|----|----|\n| cy | x@d  |\n" (test-user:text #\@)))))
