#!tuna
(import (test) (persist-text-scale-test scales) (persist-text-scale))

(test "after a restart a file and a named buffer get their scales back, and the last scale chosen is kept"
  (check-equal? 2 (persist-text-scale-test/scales:own-scale (persist-text-scale-test/scales:visit "kept.txt")))
  (check-equal? -1 (persist-text-scale-test/scales:own-scale (persist-text-scale-test/scales:named "*notes*")))
  (check-equal? -1 (persist-text-scale:last-scale)))

(test "a category of the user's own is as it was, though it starts with ~"
  (check-equal? '(3 3) (map (lambda (path) (cdr (assoc (list 'file path) (persist-text-scale:scales)))) '("~/kept.txt" "~x"))))
