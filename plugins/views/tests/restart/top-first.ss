#!tuna
(import (tuna) (views) (buffers) (views-test session) (views-test page) (views-test md))

(define (row name) (views-test/md:para '() (string-append name "\n")))

(define b (buffers:make "listing" (apply views-test/md:doc '() (map (lambda (i) (row (format "row ~a" (+ i 1)))) (iota 300)))))
(define v (views-test/session:atom-view (buffers:make "*listing-host*" (views-test/md:doc '() (views:view '((view . 302) (buffer . "listing")))))))
(define desktop (views-test/page:open 400))

(views-test/page:report! desktop v 40 0 #t)
(views-test/page:report! desktop v 1 0 #t)
(buffers:insert! b 1 (row "new 2"))
(buffers:insert! b 1 (row "new 1"))

(views-test/session:end-batch!)
