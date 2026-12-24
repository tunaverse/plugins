#!tuna
(import (tuna) (test) (test-runner) (test-browser) (test-user) (cdp) (cdp page) (options) (layout) (layout-split) (sidebar) (outline-list) (views) (ui) (design-tokens) (inter) (jetbrains-mono)
        (git-mode) (git-changes) (git-changes-test))

(define page (test-browser:open (page-options [width 1200] [height 700])))

(options:set! sidebar:size '(columns 28))
(sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed outline-list:buffer))

(define (evaluate js)
  (test-browser:wait-for-applied page)
  (let ([answer (test-browser:call
                  (lambda ()
                    (cdp-call (page-session page) "Runtime.evaluate" (list (cons "expression" js) (cons "returnByValue" #t)))))])
    (cdr (assoc "value" (cdr (assoc "result" answer))))))

(define (settle!)
  (git-changes-test:settle!)
  (test-browser:wait-for-applied page))

(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))
(define (left b) (rectangle-x b))
(define (right b) (+ (rectangle-x b) (rectangle-width b)))
(define (bottom b) (+ (rectangle-y b) (rectangle-height b)))

(define (row-with name) (format ".ui-tree-row:has([title*='~a'])" name))

(define (point-at! selector)
  (test-browser:call (lambda () (element-hover! (car (page-query page selector)))))
  (test-browser:wait-for-applied page))

(define long "a-rather-long-name-for-one-file-in-the-cart.py")
(git-changes-test:init-with-remote! "repo" "a.txt" "b.txt" (string-append "src/cart/" long) "src/checkout/payment/card.py")
(git-changes-test:commit! "repo" "a.txt")
(for-each git-changes-test:edit! (map (lambda (f) (string-append "repo/" f)) (list "a.txt" "b.txt" (string-append "src/cart/" long) "src/checkout/payment/card.py")))
(for-each (lambda (i) (git-changes-test:write! (format "repo/u~a.txt" i) "x\n")) (iota 60))
(git-changes-test:visit! "repo/a.txt")
(git-changes-test:show!)

(define (row-tops)
  (evaluate "JSON.stringify([...document.querySelectorAll('.ui-tree-row')].map((r) => r.getBoundingClientRect().top))"))

(test "every row is as high as a line, with a folder beside its name or none"
  (check-equal? 1 (evaluate "new Set([...document.querySelectorAll('.ui-tree-row')].map((r) => r.getBoundingClientRect().height)).size")))

(define (cut? selector)
  (evaluate (format "(() => { const e = document.querySelector(\"~a\"); return e.scrollWidth > e.clientWidth; })()" selector)))

(test "at 28 columns a long name is cut before the letter, or before the buttons where they show, which move no row and no letter"
  (let* ([row (row-with long)] [name (string-append row " .git-changes-name")] [letter (string-append row " .git-changes-letter")]
         [tops (row-tops)] [before (box letter)])
    (check (cut? (string-append name " .line")))
    (check (<= (right (box name)) (left before)))
    (check (> (right (box name)) (- (left before) 12)))
    (point-at! row)
    (check (<= (right (box name)) (left (box (string-append row " .ui-action")))))
    (check-equal? (list tops (left before)) (list (row-tops) (left (box letter))))
    (check-equal? 0 (evaluate "document.querySelector('.view:has(.ui-tree)').scrollLeft"))))

(test "a name with room keeps it all, and its folder alone gives way"
  (let ([name (string-append (row-with "card.py") " .git-changes-name")])
    (check (not (cut? (string-append name " .line"))))
    (check (cut? name))))

(test "a branch name too long for the header is cut, and the commits to push and the buttons are whole"
  (git-mode:run (git-changes-test:repository) (list "checkout" "-q" "-b" (string-append "feature/" (make-string 80 #\n))))
  (git-changes-test:git! "repo" "branch" "-q" "--set-upstream-to" "origin/main")
  (git-changes-test:press! "g")
  (settle!)
  (let ([header (box ".split-header")] [distance (box ".git-changes-distance")] [branch (box ".git-changes-branch")])
    (check (cut? ".git-changes-branch"))
    (check (<= (right branch) (left distance)))
    (check (not (cut? ".git-changes-distance")))
    (check (<= (right distance) (left (box ".split-header .ui-action"))))
    (check (<= (right (box ".split-header .ui-action:last-child")) (right header)))))

(test "at the panel's top, staging the first file shows the group that comes in above, right under the header"
  (git-changes-test:go! 'changes)
  (test-browser:press! page "n s")
  (settle!)
  (check-equal? "Staged" (caar (git-changes-test:groups)))
  (check-equal? (rectangle-y (box ".view:has(.ui-tree)")) (rectangle-y (box ".ui-tree-row"))))

(define (style selector property)
  (evaluate (format "getComputedStyle(document.querySelector(\"~a\")).~a" selector property)))

(test "with no changes the one row is not drawn as the row at point"
  (git-changes-test:init! "clean" "a.txt")
  (git-changes-test:visit! "clean/a.txt")
  (git-changes-test:show!)
  (settle!)
  (check-equal? '(("No changes")) (git-changes-test:groups))
  (check-equal? '("rgba(0, 0, 0, 0)" "rgba(0, 0, 0, 0)")
                (map (lambda (property) (style ".ui-tree-row" property)) '("backgroundColor" "outlineColor"))))

(define (first-name-left file)
  (evaluate (format "document.querySelector(\"~a .ui-tree-label\").getBoundingClientRect().left" (row-with file))))

(define (group-row-drawn?) (evaluate "!!document.querySelector('.git-changes-count')"))

(test "a name stands at the same place however far the list and the tree are scrolled from their group's row"
  (git-changes-test:init! "long" "a.txt")
  (for-each (lambda (i) (git-changes-test:write! (format "long/in/deep/u~a.txt" i) "x\n")) (iota 500))
  (git-changes-test:visit! "long/a.txt")
  (git-changes-test:show!)
  (for-each
    (lambda (arrangement)
      (options:set! git-changes:shown-as arrangement)
      (settle!)
      (test-browser:press! page "M-<")
      (settle!)
      (let ([at-top (first-name-left "u0.txt")])
        (test-browser:press! page "M->")
        (settle!)
        (check (not (group-row-drawn?)))
        (check-equal? at-top (first-name-left "u499.txt"))))
    (list (git-changes:arrangement list) (git-changes:arrangement tree))))
