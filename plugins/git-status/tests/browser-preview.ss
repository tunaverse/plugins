#!tuna
(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (git) (git-mode) (git-log) (git-branches) (git-status) (git-status-test)
        (git-test repositories) (views-test settled) (views-test previews) (views-test stops))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define repo (git-status-test:sample! "repo"))

(git-test/repositories:write-file! "repo/tabs" "all:\n\tcc -o x\n\t\tdeep  tab\nx\ty\tz\n")
(git-test/repositories:git! "repo" "add" "tabs")
(git-test/repositories:git! "repo" "commit" "-qm" "Tabs" "--" "tabs")
(git-test/repositories:write-file! "repo/tabs" "all:\n\tcc -o y\n\t\tdeep  tab\nx\ty\tq\n\n\tmore\n")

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

(define moves '("<end>" "<right>" "<right>" "<home>" "<left>" "<left>" "<home>" "S-<right>" "S-<right>" "S-<end>" "S-<down>" "S-<left>" "S-<home>" "S-<up>" "<right>"))

(define (check-moves! text)
  (views-test/previews:check-cursors! page (view) (reset-to! text) moves))

(test "Home, End, Left, Right and Shift with the arrows show at once where Tuna puts point and mark, in a header"
  (check-moves! "Head:"))

(test "on a folded heading"
  (check-moves! "Untracked files"))

(test "on a commit's row"
  (check-moves! "Tabs"))

(test "Up and Down through a diff with tabs show the column Tuna keeps"
  (git-status-test:go-to! "modified   tabs")
  (git-status-test:press! "TAB")
  (settle!)
  (for-each
    (lambda (text)
      (views-test/previews:check-cursors! page (view) (reset-to! text)
        '("<right>" "<right>" "<down>" "<down>" "<down>" "<down>" "<down>" "<up>" "<up>" "<up>" "<up>" "<up>" "<up>")))
    '("cc -o x" "y\tz" "all:")))

(test "the page puts a cursor where Tuna does at every place in the lines of a status buffer with its diffs open, a log and refs"
  (for-each (lambda (s) (let show ([s s]) (ui:show-section! (view) s) (for-each show (ui:section-children s)))) (ui:top-sections (views:buffer (view))))
  (settle!)
  (views-test/stops:check-stops! page)
  (for-each
    (lambda (keys)
      (git-status:show repo)
      (git-status-test:press! keys)
      (settle!)
      (views-test/stops:check-stops! page))
    '("l l" "y")))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
