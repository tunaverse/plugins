#!tuna
(import (tuna) (test) (icons) (codicons) (file-icons) (file-icons-test open-marks))

(test "where no set of file icons has a plain folder there is none, though a set of interface icons has one"
  (check (icons:has? 'folder))
  (check-equal? '(#f folder-open) (list (file-icons:for-folder "other" #f) (file-icons:for-folder "other" #t))))
