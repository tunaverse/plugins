#!tuna
(import (tuna) (test) (views) (buffers) (views-test session) (views-test page) (views-test md))

(define (row name) (views-test/md:para '() (string-append name "\n")))

(buffers:make "listing"
  (apply views-test/md:doc '() (row "new 1") (row "new 2") (map (lambda (i) (row (format "row ~a" (+ i 1)))) (iota 300))))
(buffers:make "*listing-host*" (views-test/md:doc '() (views:view '((view . 302) (buffer . "listing")))))

(test "a view that was at its top as rows came in above comes back at its top, and a page starts there"
  (check-equal? '(new follow 1) (views-test/page:placement (views-test/page:open 400) (views:find 302))))
