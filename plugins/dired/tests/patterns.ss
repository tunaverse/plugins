#!tuna
(import (tuna) (test) (test-runner) (test-user) (eval-test caught-reports) (options) (ask) (search) (views) (buffers) (document) (layout) (dired) (dired-test))

(define (patterns! . patterns)
  (options:set! ask:line-with-history-reader
    (lambda (question initial history)
      (let ([pattern (car patterns)])
        (set! patterns (cdr patterns))
        ((dired-test:answer pattern) question)))))

(define (lines) (dired-test:shown-lines))

(define (asked-and-said keys)
  (dired-test:questions)
  (let ([said (dired-test:press-for-message! keys)]) (list (dired-test:questions) said)))

(for-each (lambda (name) (dired-test:touch! (string-append "p/" name) "x\n")) '("a.log" "b.txt" "c.log" "sub.log/in.log"))

(layout:switch-to-buffer (dired:visit (dired-test:home-path "p")))

(test "% m marks the entries whose name matches, folders too and . and .. never, says how many, and unmarks them with a prefix argument"
  (patterns! "\\.log$" "^c" "")
  (check-equal? '(("Mark files (regexp): ") "3 matching files marked") (asked-and-said "% m"))
  (check-equal? '("  ." "  .." "* a.log" "  b.txt" "* c.log" "* sub.log") (lines))
  (check-equal? '(("Unmark files (regexp): ") "1 matching file unmarked") (asked-and-said "C-u % m"))
  (check-equal? '("  ." "  .." "* a.log" "  b.txt" "  c.log" "* sub.log") (lines))
  (test-user:press! "U")
  (dired:mark-matching "." (views:buffer (dired-test:view)))
  (check-equal? '("  ." "  .." "* a.log" "* b.txt" "* c.log" "* sub.log") (lines))
  (test-user:press! "U"))

(test "% d flags them for x, and unflags them with a prefix argument; * % is % m"
  (patterns! "log" "^a" "b")
  (check-equal? '(("Flag for deletion (regexp): ") "3 matching files flagged") (asked-and-said "% d"))
  (check-equal? '(("Unmark files (regexp): ") "1 matching file unmarked") (asked-and-said "C-u % d"))
  (check-equal? '("  ." "  .." "  a.log" "  b.txt" "D c.log" "D sub.log") (lines))
  (check-equal? '(("Mark files (regexp): ") "2 matching files marked") (asked-and-said "* %"))
  (check-equal? '("  ." "  .." "  a.log" "* b.txt" "D c.log" "* sub.log") (lines))
  (test-user:press! "U"))

(test "with a region, only its entries are looked at"
  (patterns! "log")
  (dired-test:goto! "b.txt")
  (test-user:press! "C-SPC n n")
  (check-equal? '(("Mark files (regexp): ") "1 matching file marked") (asked-and-said "% m"))
  (check-equal? '("  ." "  .." "  a.log" "  b.txt" "* c.log" "  sub.log") (lines))
  (views:set-mark! (dired-test:view) #f)
  (test-user:press! "U"))

(test "a bad pattern is refused in one sentence and marks nothing"
  (patterns! "(")
  (check-equal? '("Bad pattern (: incomplete input" 1) (dired-test:refused "% m"))
  (check-equal? '("  ." "  .." "  a.log" "  b.txt" "  c.log" "  sub.log") (lines)))

(test "% R renames the marked entries by pattern; each keeps its mark"
  (patterns! "log" "log")
  (test-user:press! "% m")
  (options:set! ask:line-reader (dired-test:answer "old") ask:multiple-choice-reader (lambda (question options) 'all))
  (check-equal? "Moved 3 files" (dired-test:press-for-message! "% R"))
  (check-equal? '("  ." "  .." "* a.old" "  b.txt" "* c.old" "* sub.old") (lines)))
