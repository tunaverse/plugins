#!tuna
(import (tuna) (test) (on-thread))

(test "a thunk's values come back to the caller"
  (check-equal? '(1 2) (call-with-values (lambda () (on-thread:call (lambda () (values 1 2)))) list)))

(test "what a thunk raises is raised in the caller"
  (check-equal? "lost" (guard (c [(string? c) c]) (on-thread:call (lambda () (raise "lost"))))))
