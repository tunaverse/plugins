#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (options) (layout) (sidebar) (outline-list) (views) (ui) (design-tokens)
        (transient-test) (git-changes) (git-changes-test))

(define page (test-browser:open (page-options [width 390] [height 844])))

(sidebar:add! "Source Control" 'source-control git-changes:buffer (sidebar:collapsed outline-list:buffer))

(git-changes-test:init! "repo" "a.txt" "b.txt")
(for-each git-changes-test:edit! '("repo/a.txt" "repo/b.txt"))
(git-changes-test:visit! "repo/a.txt")
(git-changes-test:show!)
(test-browser:wait-for-applied page)

(define (query selector) (test-browser:call (lambda () (car (page-query page selector)))))
(define (box selector) (test-browser:call (lambda () (element-box (car (page-query page selector))))))

(define (within-window? b)
  (and (>= (rectangle-x b) 0) (>= (rectangle-y b) 0) (<= (+ (rectangle-x b) (rectangle-width b)) 390) (<= (+ (rectangle-y b) (rectangle-height b)) 844)))

(test "at 390 px the header's button opens the menu under the header, whole, and an entry clicked in it runs"
  (test-browser:click! page (query ".split-header .ui-action:last-child"))
  (test-runner:wait-until transient-test:menu)
  (test-browser:wait-for-applied page)
  (let ([menu (box ".transient-menu")] [header (box ".split-header")])
    (check (within-window? menu))
    (check (>= (rectangle-y menu) (+ (rectangle-y header) (rectangle-height header))))
    (check (< (rectangle-y menu) (+ (rectangle-y header) (* 3 (rectangle-height header))))))
  (test-browser:click! page (query ".transient-entry:has(.transient-key:is([data-face]))"))
  (test-runner:wait-until (lambda () (equal? "Fetch" (car (transient-test:menu))))))
