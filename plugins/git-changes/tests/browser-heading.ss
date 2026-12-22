(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (layout) (layout-split) (sidebar) (views) (tables) (design-tokens)
        (header-line) (git-mode) (git-changes) (git-changes-test))

(define page (test-browser:open (page-options [width 1200] [height 700] [color-scheme (color-scheme light)])))

(sidebar:add! "Source Control" 'source-control git-changes:buffer)

(define (settle!)
  (git-changes-test:settle!)
  (test-browser:wait-for-applied page)
  (git-changes-test:settle!))

(define (boxes selector)
  (test-browser:wait-for-applied page)
  (let ([within-view (format ".layout-view:has(> #view-~a) ~a" (views:id (git-changes-test:view)) selector)])
    (test-browser:call (lambda () (map element-box (page-query page within-view))))))

(define (bottom box) (+ (rectangle-y box) (rectangle-height box)))
(define (right box) (+ (rectangle-x box) (rectangle-width box)))

(git-changes-test:init! "repo" "a.txt" "b.txt")
(for-each git-changes-test:edit! '("repo/a.txt" "repo/b.txt"))
(for-each (lambda (i) (git-changes-test:write! (format "repo/u~a.txt" i) "x\n")) (iota 60))
(git-changes-test:visit! "repo/a.txt")
(git-changes-test:show!)

(define (first-row-gap above)
  (let ([row (car (boxes ".ui-tree-row"))]) (- (rectangle-y row) above)))

(define (stage-first!)
  (git-changes-test:go! 'changes)
  (test-browser:press! page "n s")
  (settle!)
  (check-equal? "Staged" (caar (git-changes-test:groups))))

(test "at the panel's top, staging the first file shows the group that comes in above, right under the heading"
  (check-equal? 0 (first-row-gap (bottom (car (boxes "> .header-line")))))
  (stage-first!)
  (check-equal? 0 (first-row-gap (bottom (car (boxes "> .header-line"))))))

(test "and at the view's edge in a panel with no heading"
  (git-changes-test:go! 'staged)
  (test-browser:press! page "u")
  (tables:remove! header-line:segments git-changes:heading)
  (settle!)
  (stage-first!)
  (check-equal? 0 (first-row-gap (rectangle-y (car (boxes "> .view")))))
  (tables:set! header-line:segments git-changes:heading 50)
  (settle!))

(test "a branch name too long for the panel is cut inside it"
  (let ([short (car (boxes ".git-changes-heading"))])
    (git-mode:run (git-changes-test:repository) (list "checkout" "-q" "-b" (string-append "feature/" (make-string 80 #\n))))
    (settle!)
    (let ([long (car (boxes ".git-changes-heading"))] [line (car (boxes "> .header-line"))])
      (check (> (rectangle-width long) (rectangle-width short)))
      (check (< (right long) (right line))))))
