#!tuna
(import (tuna) (test) (test-user) (buffers) (views) (layout) (folding) (folding-test))

(define text "* A\nbegin\nx|\n  begin\n  y\n  end\nend\n\nz\n")

(test "C-c @ C-h hides the innermost block at point to its last line holding more than blanks, and puts point at the fold's end, as hs-hide-block"
  (check-equal? (list "* A\nbegin…\n\nz\n" '((9 . 33)) 33 '() #f) (folding-test:run text (list "C-c @ C-h")))
  (check-equal? (list "* A\nbegin\nx\n  begin…\nend\n\nz\n" '((19 . 29)) 29 '() #f)
    (folding-test:run "* A\nbegin\nx\n  begin\n  y|\n  end\nend\n\nz\n" (list "C-c @ C-h"))))

(test "C-c @ C-c shows the block hidden from point's place after C-c @ C-h, and hides one when none is hidden, as hs-toggle-hiding"
  (check-equal? (list "* A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\n" '() 33 '() #f)
    (folding-test:run text (list "C-c @ C-h" "C-c @ C-c")))
  (check-equal? (list "* A\nbegin…\n\nz\n" '((9 . 33)) 33 '() #f) (folding-test:run text (list "C-c @ C-c"))))

(test "C-c @ C-c on the first line of a hidden block shows it and the blocks inside, as hs-show-block finds the block at the line's end"
  (folding-test:run "* A\nbegin\nx\n  begin\n  y|\n  end\nend\n\nz\n" (list "C-c @ C-h"))
  (check-equal? (list "* A\nbegin…\n\nz\n" '((9 . 33)) 4 '("Hiding all blocks...done") #f)
    (folding-test:press-all! (list "C-c @ C-M-h")))
  (check-equal? (list "* A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\n" '() 4 '() #f)
    (folding-test:press-all! (list "C-c @ C-c"))))

(test "C-c @ C-M-h hides the outermost blocks only, and C-c @ C-M-s shows every block, as hs-hide-all and hs-show-all"
  (check-equal? (list "* A\nbegin…\n\nz\nbegin…\n" '((9 . 33) (42 . 48)) 2 '("Hiding all blocks...done") #f)
    (folding-test:run "* |A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\nbegin\nw\nend\n" (list "C-c @ C-M-h")))
  (check-equal? (list "* A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\nbegin\nw\nend\n" '() 2 '("Showing all blocks ... done") #f)
    (folding-test:press-all! (list "C-c @ C-M-s"))))

(test "a block of one line folds nothing, and C-c @ C-h there hides the block holding it"
  (check-equal? (list "* A\nblock\nz\n" '() 6 '() #f) (folding-test:run "* A\nbl|ock\nz\n" (list "C-c @ C-h")))
  (check-equal? (list "* A\nbegin…\nz\n" '((9 . 19)) 19 '() #f) (folding-test:run "* A\nbegin\nbl|ock\nend\nz\n" (list "C-c @ C-h"))))

(test "outline commands keep block folds, and block commands keep outline folds"
  (check-equal? (list "* A\nbegin…\n\nz\n" '((9 . 33)) 33 '() #f) (folding-test:run text (list "C-c @ C-h" "C-c @ C-a")))
  (check-equal? (list "* A…\n" '((3 . 36)) 2 '("Showing all blocks ... done") #f)
    (folding-test:run "* |A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\n" (list "C-c @ C-d" "C-c @ C-M-s"))))

(test "show-block shows the block hidden from point's place, as hs-show-block"
  (folding-test:run text (list "C-c @ C-h"))
  (check-equal? (list "* A\nbegin\nx\n  begin\n  y\n  end\nend\n\nz\n" '() 33 '() #f)
    (folding-test:run-in! (folding-test:view) folding:show-block)))

(test "C-c @ C-h on a block's first line puts point at the fold's end, as hs-hide-block"
  (check-equal? (list "* A\nbegin…\nz\n" '((9 . 15)) 15 '() #f) (folding-test:run "* A\nbe|gin\nx\nend\nz\n" (list "C-c @ C-h"))))
