#!tuna
(import (tuna) (test) (options) (brouter) (brouter-test server))

(define server (start-server-of-areas))
(options:set! brouter:tiles-address (string-append (server-url server) "/segments4/"))

(define boulder '(-105.2797 . 40.015))

(test "an area that is not on disk is needed, with its size and server, one of open sea is not, and it is fetched and removed"
  (let ([needs (brouter:area-needs '("W110_N40" "W115_N40"))])
    (check-equal? '("W110_N40") (map brouter:need-name needs))
    (check-equal? '(15) (map brouter:need-size needs))
    (check-equal? (server-url server) (string-append "http://" (brouter:need-server (car needs))))
    (brouter:fetch! needs)
    (check-equal? '(("W110_N40" . 15)) (brouter:areas))
    (check-equal? '() (brouter:area-needs '("W110_N40")))
    (brouter:remove-area! "W110_N40")
    (check-equal? '() (brouter:areas))))

(test "a way near an area's edge asks for the area beside it too"
  (check (member "W110_N40" (map brouter:need-name (brouter:needs '((-105.28 . 39.98)))))))

(define (failure from to)
  (guard (c [(brouter:failed? c) (brouter:failed-reason c)])
    (brouter:route from to 'gravel '())))

(test "what a running server refuses is told by its reason"
  (options:set! brouter:server-address (server-url server))
  (check-equal? 'far-from (failure '(1 . 1) '(2 . 2)))
  (check-equal? 'far-to (failure '(2 . 2) '(1 . 1)))
  (check-equal? 'no-data (failure '(3 . 3) '(4 . 4)))
  (check-equal? 'apart (failure boulder '(5 . 5))))

(test "preferences are filled in and put in one order, and unknown ones refused"
  (check-equal? (brouter:normalize-preferences '((avoid steps main-roads) (surface . paved)))
    (brouter:normalize-preferences '((surface . paved) (avoid main-roads steps) (way . best))))
  (check-equal? #f (guard (c [(assertion-violation? c) #f]) (brouter:normalize-preferences '((avoid bridges))))))
