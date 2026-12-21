(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (git) (git-mode) (git-status) (git-status-test)
        (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define repo (git-status-test:sample! "repo"))

(git-status:show repo)

(define (view) (layout:selected-view))

(define (settle!)
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(settle!)

(define (reset-to! text)
  (lambda ()
    (git-status-test:go-to! text)
    (settle!)))

(test "Down and Up go through a status buffer's headings and files at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) (reset-to! "Untracked files")
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowUp" . "<up>"))))

(test "Down and Up go through a file's diff, shown under its heading, at once"
  (git-status-test:go-to! "modified   a.py")
  (git-status-test:press! "TAB")
  (settle!)
  (views-test/previews:check-keys! page (view) (reset-to! "modified   a.py")
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowDown" . "<down>")
      ("ArrowRight" . "<right>") ("ArrowRight" . "<right>") ("ArrowDown" . "<down>") ("ArrowUp" . "<up>"))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
