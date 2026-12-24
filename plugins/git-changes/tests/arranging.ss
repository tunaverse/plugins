#!tuna
(import (tuna) (test) (test-user) (options) (ask) (views) (ui) (git) (git-changes) (git-status-test) (git-test repositories) (git-changes-test))

(define edit! git-changes-test:edit!)
(define write! git-changes-test:write!)
(define git! git-changes-test:git!)
(define go! git-changes-test:go!)
(define press! git-changes-test:press!)
(define at git-changes-test:at)
(define outline git-changes-test:outline)

(define files '("README.md" "Alpha.txt" "beta.txt" "file10.txt" "file9.txt" "gone.txt" "src/main.py" "src/cart/basket.py" "src/checkout/payment/card.py"))
(apply git-changes-test:init! "shop" "zebra.txt" files)
(for-each (lambda (f) (edit! (string-append "shop/" f))) (remove "gone.txt" files))
(delete-file (git-changes-test:path "shop/gone.txt"))
(git! "shop" "mv" "zebra.txt" "src/aardvark.txt")
(git-changes-test:visit! "shop/README.md")
(git-changes-test:show!)

(define (changes)
  (cdr (assoc "Changes" (git-changes-test:groups))))

(define (sorted-by! order)
  (options:set! git-changes:sort order)
  (git-changes-test:settle!))

(define (all-with keys)
  (press! keys)
  (outline))

(test "by path a folder's own files come before its folders', letters compare without case and numbers by value"
  (check-equal? '("Alpha.txt" "beta.txt" "file9.txt" "file10.txt" "gone.txt" "README.md" "main.py" "basket.py" "card.py") (changes)))

(test "by name the folder does not count, and by status files go by its word, then by path"
  (sorted-by! (git-changes:sorting name))
  (check-equal? '("Alpha.txt" "basket.py" "beta.txt" "card.py" "file9.txt" "file10.txt" "gone.txt" "main.py" "README.md") (changes))
  (sorted-by! (git-changes:sorting status))
  (check-equal? '("gone.txt" "Alpha.txt" "beta.txt" "file9.txt" "file10.txt" "README.md" "main.py" "basket.py" "card.py") (changes)))

(define by-path
  '("Staged" "  src" "    aardvark.txt"
    "Changes" "  src" "    cart" "      basket.py" "    checkout/payment" "      card.py" "    main.py"
    "  Alpha.txt" "  beta.txt" "  file9.txt" "  file10.txt" "  gone.txt" "  README.md"))

(define by-status
  '("Staged" "  src" "    aardvark.txt"
    "Changes" "  src" "    cart" "      basket.py" "    checkout/payment" "      card.py" "    main.py"
    "  gone.txt" "  Alpha.txt" "  beta.txt" "  file9.txt" "  file10.txt" "  README.md"))

(test "v shows a tree, folders before files and a folder that holds a folder alone joined to it, in each order, and the list again"
  (let ([listed (outline)])
    (go! 'staged)
    (check-equal? by-status (all-with "v"))
    (sorted-by! (git-changes:sorting name))
    (check-equal? by-path (outline))
    (sorted-by! (git-changes:sorting path))
    (check-equal? by-path (outline))
    (sorted-by! (git-changes:sorting status))
    (check-equal? listed (all-with "v"))
    (sorted-by! (git-changes:sorting path))))

(test "sort-by asks for the order"
  (options:set! ask:choice-reader git-status-test:choice-answer)
  (git-status-test:answer! "name")
  (git-changes-test:show!)
  (press! "? o")
  (check-equal? '("Sort by: ") (git-status-test:take-asked!))
  (check-equal? '("Alpha.txt" "basket.py" "beta.txt") (list-head (changes) 3))
  (git-changes:sort-by (git-changes:sorting path))
  (git-changes-test:settle!))

(define (button-titles group folder)
  (map (lambda (b) (test-user:element-attribute b "aria-label"))
       (test-user:elements (git-changes-test:row-element group folder) "ui-action")))

(define (count group folder)
  (let ([e (git-changes-test:part (git-changes-test:row-element group folder) "git-changes-hidden")]) (and e (test-user:element-text e))))

(test "a folder has the buttons of its group, and tells how many files it holds while it is closed"
  (press! "v")
  (check-equal? '(("Unstage") ("Discard changes" "Stage")) (list (button-titles 'staged "src/") (button-titles 'changes "src/checkout/payment/")))
  (check-equal? #f (count 'changes "src/"))
  (go! 'changes "src/")
  (press! "TAB")
  (check-equal? "3" (count 'changes "src/"))
  (check-equal? '("Changes" "  src" "  Alpha.txt") (list-head (list-tail (outline) 3) 3)))

(test "what is closed stays closed through a refresh, and through the list and back"
  (press! "g")
  (check-equal? "3" (count 'changes "src/"))
  (press! "v")
  (check-equal? 9 (length (changes)))
  (press! "v")
  (check-equal? "3" (count 'changes "src/"))
  (go! 'changes "src/")
  (press! "TAB")
  (check-equal? by-path (outline)))

(define (below-src) (list-head (list-tail (outline) 4) 8))

(test "a folder joined to another has a row of its own once a file changes beside it, and stays closed"
  (go! 'changes "src/checkout/payment/")
  (press! "TAB")
  (write! "shop/src/checkout/cart.txt" "x\n")
  (git! "shop" "add" "--intent-to-add" "src/checkout/cart.txt")
  (press! "g")
  (check-equal? '("  src" "    cart" "      basket.py" "    checkout" "      payment" "      cart.txt" "    main.py" "  Alpha.txt") (below-src))
  (check-equal? '(changes "src/checkout/payment/") (at))
  (git! "shop" "rm" "-qf" "src/checkout/cart.txt")
  (press! "g")
  (check-equal? "1" (count 'changes "src/checkout/payment/"))
  (press! "TAB"))

(test "after each command point is on the row that took the place of the one that went, or on the one before, whose folders may have gone too"
  (go! 'changes "src/cart/basket.py")
  (press! "s")
  (check-equal? '(changes "src/checkout/payment/") (at))
  (go! 'changes "src/checkout/payment/card.py")
  (press! "s")
  (check-equal? '(changes "src/main.py") (at))
  (press! "s")
  (check-equal? '(changes "Alpha.txt") (at))
  (check-equal? '("Staged" "  src" "    cart" "      basket.py" "    checkout/payment" "      card.py" "    aardvark.txt" "    main.py") (list-head (outline) 8))
  (go! 'staged "src/cart/basket.py")
  (press! "u")
  (check-equal? '(staged "src/checkout/payment/") (at))
  (go! 'changes "README.md")
  (press! "s")
  (check-equal? '(changes "gone.txt") (at)))

(test "s, u and k on a folder act on its files, a half-staged one among them"
  (git! "shop" "reset" "-q" "--hard")
  (for-each (lambda (f) (edit! (string-append "shop/" f))) '("src/main.py" "src/cart/basket.py" "beta.txt"))
  (git! "shop" "add" "src/main.py")
  (edit! "shop/src/main.py")
  (press! "g")
  (go! 'changes "src/")
  (press! "s")
  (check-equal? " M beta.txt\nM  src/cart/basket.py\nM  src/main.py\n" (git-changes-test:short "shop"))
  (go! 'staged "src/")
  (press! "u")
  (check-equal? " M beta.txt\n M src/cart/basket.py\n M src/main.py\n" (git-changes-test:short "shop"))
  (go! 'changes "src/")
  (git-status-test:answer! #t)
  (press! "k")
  (check-equal? '("Discard 2 files? ") (git-status-test:take-asked!))
  (check-equal? '("Changes" "  beta.txt") (outline)))

(test "a folder's button acts on its files, or on every marked row when it is marked"
  (for-each (lambda (f) (edit! (string-append "shop/" f))) '("src/main.py" "src/cart/basket.py" "Alpha.txt"))
  (press! "g")
  (go! 'changes "Alpha.txt")
  (git-changes-test:click-button! 'changes "src/cart/" "Stage")
  (check-equal? '("Staged" "  src/cart" "    basket.py") (list-head (outline) 3))
  (check-equal? '(changes "Alpha.txt") (at))
  (git-changes-test:mark! 'changes "src/")
  (git-changes-test:mark! 'changes "beta.txt")
  (git-changes-test:click-button! 'changes "src/" "Stage")
  (check-equal? '("Changes" "  Alpha.txt") (list-tail (outline) 6)))

(test "RET and a click open and close a folder, and its files show their diffs"
  (go! 'staged "src/")
  (press! "RET")
  (check-equal? "2" (count 'staged "src/"))
  (git-changes-test:click! 'staged "src/")
  (check-equal? #f (count 'staged "src/"))
  (check-equal? '((git-changes:find-file "No file at point"))
                (git-status-test:reports-during (lambda () (go! 'staged "src/") (press! "o")))))
