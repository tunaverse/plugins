#!tuna
(import (tuna) (test) (test-user) (test-runner) (org) (views) (layout) (buffers) (document) (modes) (editing) (undo) (echo-area) (options))

(define (view) (layout:selected-view))
(define (buffer) (views:buffer (view)))
(define (text) (test-user:text #\@))
(define (show! text)
  (test-user:show! text #\@)
  (modes:set-major-mode org:mode (buffer))
  (test-user:settle))
(define (align key before after)
  (show! before)
  (test-user:press! key)
  (check-equal? after (text))
  (test-user:press! "C-/")
  (check-equal? before (text)))

(test "TAB skips the header rule and aligns numeric columns, leaving the caption, formula and next table alone"
  (align "TAB" "#+caption: Travel\n|Stop|Cost@|\n|--+--|\n|A|9|\n|Hill|12|\n#+TBLFM: $2=1\n\n|x|y|\n"
               "#+caption: Travel\n| Stop | Cost |\n|------+------|\n| @A    |    9 |\n| Hill |   12 |\n#+TBLFM: $2=1\n\n|x|y|\n"))

(test "S-TAB skips a rule in reverse, keeps indentation and measures wide and combining characters in columns"
  (align "S-TAB" "  |山|é|\n  |--+--|\n  |@x|cat|" "  | 山 | @é   |\n  |----+-----|\n  | x  | cat |"))

(test "RET goes down to the same column, inserting a row before a rule or at the end"
  (align "RET" "|a|b@|\n|--+--|\n|x|y|\n" "| a | b |\n|   | @  |\n|---+---|\n| x | y |\n")
  (align "RET" "|a|b@|\n|x|y|\n" "| a | b |\n| x | @y |\n")
  (align "RET" "|a|b@|" "| a | b |\n|   | @  |\n")
  (align "TAB" "|a|b@|\n|---+---|\n" "| a | b |\n| @  |   |\n|---+---|\n"))

(test "the two outer edges break the line; a leading bar enters the first field on TAB"
  (align "RET" "@|a|b|\n" "\n@|a|b|\n")
  (align "RET" "|a|b|@\n" "|a|b|\n@\n")
  (align "TAB" "@|a|b|\n" "| @a | b |\n")
  (align "TAB" "|@" "| @  |"))

(test "table keys leave block text alone and ordinary RET splits prose"
  (align "RET" "#+begin_example\n|a@|b|\n#+end_example\n" "#+begin_example\n|a\n@|b|\n#+end_example\n")
  (align "RET" "* H\nhe@re\n" "* H\nhe\n@re\n"))

(test "a failed motion, a read-only edit and a rule containing text leave the rows untouched"
  (for-each
    (lambda (before key read-only?)
      (show! before)
      (buffers:set-read-only! (buffer) read-only?)
      (check (pair? (test-runner:reports-during (lambda () (test-user:press! key)))))
      (check-equal? before (text)))
    '("|@a|b|\n" "|@a|b|\n" "|@a|b|\n|-write|here|\n") '("S-TAB" "TAB" "TAB") '(#f #t #f)))

(test "two cursors in one table align once and keep their own destinations"
  (show! "|@a|b|\n|c|d|\n")
  (views:add-cursor! (view) 8)
  (test-user:press! "TAB")
  (check-equal? "| a | b |\n| c | d |\n" (document:text (buffers:document (buffer))))
  (check-equal? '(7 17) (list-sort < (map views:cursor-point (views:cursors (view)))))
  (test-user:press! "C-/")
  (check-equal? "|a|b|\n|c|d|\n" (document:text (buffers:document (buffer)))))

(test "two cursors in the same row advance independently, without moving another view's point off its word"
  (show! "|@a|b|ccc|\n")
  (views:add-cursor! (view) 4)
  (let ([other (views:make (buffer))])
    (views:set-point! other 7)
    (test-user:press! "TAB")
    (check-equal? '(7 11) (list-sort < (map views:cursor-point (views:cursors (view)))))
    (check-equal? 12 (views:point other))))

(test "mixed prose and table cursors refuse RET rather than tearing a row in two"
  (show! "he@re\n|a|b|\n")
  (views:add-cursor! (view) 7)
  (check (pair? (test-runner:reports-during (lambda () (test-user:press! "RET")))))
  (check-equal? "here\n|a|b|\n" (document:text (buffers:document (buffer)))))

(test "the tab in a cell advances from its starting column without turning into spaces"
  (align "TAB" "|a@|foo|\n|she\the|b|\n" "| a        | @foo |\n| she\the | b   |\n"))

(test "a later tab starts after the earlier columns have been padded, using the buffer's tab width"
  (show! "|a|z@|q|\n|long|ab\tc|x|\n")
  (buffers:with-buffer (buffer) (options:set-local! views:tab-width 4))
  (test-user:press! "TAB")
  (check-equal? "| a    | z    | @q |\n| long | ab\tc | x |\n" (text)))
