#!tuna
(import (tuna) (test) (test-user) (buffers) (document) (files) (undo-log-test session))

(define b (files:visit (undo-log-test/session:home-path "e.txt")))
(test-user:settle)
(test "every edit since the text the save wrote is back"
  (check-equal? "three two one echo\n" (document:text (buffers:document b))))
(exit)
