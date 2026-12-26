#!tuna
(import (tuna) (test) (diff-mode lines))

(define (read-strictly lines)
  (let loop ([lines lines] [old 0] [new 0] [kinds '()])
    (if (null? lines)
        (reverse kinds)
        (let*-values ([(line) (values (car lines))]
                      [(kind old new) (line-kind old new (and (> (string-length line) 0) (string-ref line 0)) (lambda () line))])
          (loop (cdr lines) old new (cons (if (symbol? kind) kind 'hunk) kinds))))))

(define whole
  '("diff --git a/x b/x" "index 1..2 100644" "--- a/x" "+++ b/x" "@@ -1,3 +1,3 @@ fn" " one" "--- two" "+++ three" "" "\\ No newline at end of file"))

(define whole-kinds '(file-header file-header file-header file-header hunk context minus plus context no-newline))

(test "a whole diff reads the same strictly and as a piece; a hunk's counted lines that look like file headers are its own"
  (check-equal? whole-kinds (read-strictly whole))
  (check-equal? whole-kinds (map (lambda (k) (if (symbol? k) k 'hunk)) (piece-kinds whole))))

(test "without a header, or past the counts, a piece's signs still count and a strict reading's do not"
  (check-equal? '(header header header) (read-strictly '("-a" "+b" " c")))
  (check-equal? '(minus plus context) (piece-kinds '("-a" "+b" " c")))
  (check-equal? '(hunk minus header) (read-strictly '("@@ -1 +0,0 @@" "-a" "-b")))
  (check-equal? '(minus minus plus) (cdr (map (lambda (k) (if (symbol? k) k 'hunk)) (piece-kinds '("@@ -1 +0,0 @@" "-a" "-b" "+c"))))))

(test "in a piece --- and +++ lines no hunk counts are headers, also before a hunk header that counts too large would run into"
  (check-equal? '(file-header file-header minus plus) (piece-kinds '("--- a/x" "+++ b/x" "-a" "+b")))
  (check-equal? '(minus file-header file-header)
    (cdr (map (lambda (k) (if (symbol? k) k 'hunk))
              (list-head (piece-kinds '("@@ -1,9 +1,9 @@" "-a" "--- a/y" "+++ b/y" "@@ -1 +1 @@")) 4)))))

(test "a hunk header without ranges is a hunk header in a piece alone"
  (check-equal? '(hunk-header plus) (piece-kinds '("@@ def f @@" "+a")))
  (check-equal? '(header) (read-strictly '("@@ def f @@"))))

(test "a hunk header's line is split where its function starts"
  (let ([parts '()] [line "@@ -1 +1 @@ fn"])
    (paint-line (parse-header line) 0 (string-length line) values (lambda (a z kind) (set! parts (cons (list a z kind) parts))))
    (check-equal? '((0 11 hunk-header) (11 14 function)) (reverse parts))))
