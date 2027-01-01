#!tuna
(import (tuna) (test) (health store))

(test "a store of an older layout is refused, not read"
  (check-raises (lambda (c) (equal? "The health data in ~a has an older layout, which this version of the health plugin cannot read"
                                    (condition-message c)))
    (health/store:phones)))
