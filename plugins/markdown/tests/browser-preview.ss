(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (document) (markdown) (markdown-test page)
        (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 800] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (markdown-test/page:make "*table*" "Intro.\n\n| a | bb |\n|---|---|\n| one | two |\n| three | four |\n\nAfter.\n"))

(layout:switch-to-buffer b)

(define (view) (layout:selected-view))

;; The cell "a" starts at 13 and "three" at 38.
(define (reset-to! at)
  (lambda ()
    (views:set-point! (view) at)
    (test-browser:wait-for-applied page)
    (views-test/settled:settle! page (views:id (view)))))

(test "Down and Up in a table go to the cell in the same column at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) (reset-to! 13)
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>") ("ArrowUp" . "<up>"))))

(test "from inside a cell, they go as far into the cell beside"
  (views-test/previews:check-keys! page (view) (reset-to! 40)
    '(("ArrowUp" . "<up>") ("ArrowUp" . "<up>") ("ArrowDown" . "<down>"))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
