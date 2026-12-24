#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (git) (git-mode) (git-status) (git-sequence)
        (git-status-test) (git-sequence-test) (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define repo (git-sequence-test:repository!))

(git-status:show repo)
(git-status-test:settle!)
(git-sequence-test:go-to-commit! "Add x")
(git-status-test:press! "r")
(git-status-test:press-done! "i")

(define todo (git-status-test:wait-until-shown "git-rebase-todo"))

(define (view) (layout:selected-view))

(define (reset!)
  (git-sequence-test:go-to-line! todo 1)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(test "n, p, Down and Up go from step to step of a rebase's list at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) reset!
    '(("n" . "n") ("ArrowDown" . "<down>") ("p" . "p") ("ArrowUp" . "<up>") ("n" . "n"))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
