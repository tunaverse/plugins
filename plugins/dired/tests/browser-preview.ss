(import (tuna) (test) (test-browser) (cdp page) (views) (layout) (buffers) (editing) (dired) (dired-test) (views-test settled) (views-test previews))

(for-each (lambda (name) (dired-test:touch! (string-append "d/" name) "x\n")) '("alpha.txt" "beta.txt" "gamma.txt" "delta.txt"))

(define page (test-browser:open (page-options [width 900] [height 600]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define b (dired:visit (dired-test:home-path "d")))

(layout:switch-to-buffer b)

(define (view) (layout:selected-view))

(define (reset!)
  (dired-test:goto! "alpha.txt")
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (view))))

(test "n, p, Down and Up go from name to name at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (view) reset!
    '(("n" . "n") ("ArrowDown" . "<down>") ("p" . "p") ("ArrowUp" . "<up>") ("ArrowUp" . "<up>") ("ArrowDown" . "<down>"))))

(test "a move from a name's middle goes to the next name's start"
  (views-test/previews:check-keys! page (view)
    (lambda () (reset!) (views:set-point! (view) (+ (views:point (view)) 3)) (test-browser:wait-for-applied page) (views-test/settled:settle! page (views:id (view))))
    '(("ArrowDown" . "<down>") ("ArrowDown" . "<down>"))))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
