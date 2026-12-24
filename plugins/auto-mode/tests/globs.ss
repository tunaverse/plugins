#!tuna
(import (tuna) (test) (auto-mode globs))

(test "a pattern with *, ? or / is a glob"
  (check-equal? '(#t #t #t #f #f) (map glob? '("*.c" "a?" "a/b" "a.c" ""))))

(test "best-glob gives the matching entry with the most characters that are not * or ?, the first of equal ones, and #f for none"
  (let ([entries '(("*.ts" . short) ("a.ts" . no-glob) ("*.d.ts" . long) ("a.d.*s" . second) (5 . number))])
    (check-equal? '(("*.d.ts" . long) ("*.ts" . short) #f)
                  (map (lambda (name) (best-glob entries name)) '("/p/a.d.ts" "a.ts" "a.c")))))
