#!tuna
(import (tuna) (test) (test-runner) (icons) (icons-test pictures))

(test "with no set of interface icons loaded, every name is its text and none is warned of"
  (check-equal? '()
    (test-runner:reports-during
      (lambda () (check-equal? '("×" "") (list (icons:icon 'close "×") (icons:icon 'console)))))))
