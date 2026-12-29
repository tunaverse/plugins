#!tuna
(import (tuna) (views) (buffers) (views-test session))

(define notes (views-test/session:make-notes!))
(define v (views-test/session:atom-view (views-test/session:make-host!)))

(for-each (lambda (name)
            (views:set-buffer! v (buffers:make name "one\ntwo\nthree\n"))
            (views:set-point! v 4))
  '("*made-late*" "*withdrawn*" "*unpromised*"))
(views:set-buffer! v notes)

(views-test/session:end-batch!)
