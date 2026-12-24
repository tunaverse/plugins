#!tuna
(import (tuna) (test) (test-user) (test-browser) (cdp page) (proced) (proced-test) (options) (views) (layout) (buffers)
        (views-test settled) (views-test previews))

(define page (test-browser:open (page-options [width 1000] [height 700]) views-test/previews:script))

(views-test/settled:evaluate page views-test/settled:install-js)

(define sleeps (map (lambda (i) (proced-test:start-sleep!)) (iota 4)))

(proced-test:only-ours!)

(options:set! proced:format (list proced:pid proced:args))

(layout:select! (car (layout:views)))
(views:with-view (layout:selected-view) (proced:show))
(proced-test:wait-for-rows 4)
(proced-test:wait-for-rewrite)
(options:set! proced:auto-update? #f)
(test-browser:wait-for-applied page)

(define (reset!)
  (views:set-point! (proced-test:view) (proced-test:line-start 1))
  (test-browser:wait-for-applied page)
  (views-test/settled:settle! page (views:id (proced-test:view))))

(define keys '(("n" . "n") ("ArrowDown" . "<down>") ("p" . "p") ("ArrowDown" . "<down>") ("ArrowUp" . "<up>")))

(test "n, p, Down and Up go to the goal attribute's cell of each row at once, where Tuna puts the cursor"
  (views-test/previews:check-keys! page (proced-test:view) reset! keys))

(test "with no goal attribute, they move by rows at once"
  (proced-test:set-local! proced:goal-attribute #f)
  (views-test/previews:check-keys! page (proced-test:view) reset! keys))

(test "nothing the page showed raised"
  (check-equal? '#() (views-test/previews:errors page)))
