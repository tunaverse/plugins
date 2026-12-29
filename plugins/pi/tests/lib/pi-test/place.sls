#!tuna
(plugin (pi-test place))
(import (tuna) (views) (buffers) (document) (pi-test chat))

(define (line-of view text)
  (let ([b (views:buffer view)])
    (document:line (buffers:document b) (pi-test/chat:position-of b text))))

;; The line at a view's top and the lines from it, as words that a
;; restart may be checked against.
(define (top view)
  (let* ([doc (buffers:document (views:buffer view))] [n (document:line doc (views:edges-start (views:edges view #f)))])
    (list n (buffers:text-between doc (document:line-start doc n) (document:line-start doc (+ n 3))))))
