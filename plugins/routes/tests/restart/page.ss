#!tuna
(import (tuna) (test) (buffers) (routes) (routes model) (routes page))

;; The page was open on a saved route, and one click adding was on, in the
;; Tuna that ran before this one.
;; A test loads the plugin after its start has ended, which is what reopens
;; the page.
(test "the planner's page is made again under its name, with its switch"
  (routes/page:reopen!)
  (check-equal? (getenv "ROUTES_PAGE") (buffers:name (routes/page:buffer)))
  (check (routes/page:viewing))
  (check (routes/page:one-click?)))
