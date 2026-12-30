#!tuna
(import (tuna) (test) (houses list))

(test "what the last run chose"
  (check-equal? 'kept (houses/list:current-view))
  (check-equal? '(built . #t) (houses/list:order))
  (check-equal? '(built price address) (houses/list:columns)))
