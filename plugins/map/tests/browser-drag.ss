#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (web) (buffers) (document) (views)
        (layout) (editing) (hooks) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define heard '())

(define (hear . what) (set! heard (append heard (list what))))

(hooks:add! map:ground-pressed (lambda (m place mods posn) (hear 'ground place mods)))

(hooks:add! map:line-pressed (lambda (m from to place mods posn) (hear 'line from to)))

(hooks:add! map:point-pressed (lambda (m key posn) (hear 'press key)))

(hooks:add! map:point-dragged (lambda (m key place) (hear 'point key place)))

(hooks:add! map:line-dragged (lambda (m from to place) (hear 'pulled from to place)))

(map:set-tracks! m '())

(map:set-points! m '((9.97 50.0 "w" 1) (10.03 50.0 "e" 2)))

(map:set-stretches! m (list (map:stretch 1 2 #f '((9.97 . 50.0) (10.03 . 50.0)))))

(map:set-gestures! m '(press drag))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (applied!) (test-browser:wait-for-applied page))

(define (heard! n)
  (test-runner:wait-until (lambda () (>= (length heard) n)))
  (applied!))

(define (place longitude latitude)
  (map-test/page:place page longitude latitude))

;; The line is hit once it has been fetched, which the handle under the
;; pointer tells.
(test "a line has a handle under the pointer"
  (applied!)
  (map-test/page:wait-for-maps page 1)
  (map-test/page:settled page 0)
  (let-values ([(x y) (place 10.0 50.0)])
    (test-runner:wait-until
      (lambda ()
        (map-test/page:mouse page "mouseMoved" (+ x 1) y)
        (map-test/page:mouse page "mouseMoved" x y)
        (js "Boolean(document.querySelector('.map-handle'))")))))

(test "a drag of the line tells once of a point pulled out of it, and moves neither the map nor point"
  (let ([before (map-test/page:longitude page 0)]
        [point (views:point (layout:selected-view))])
    (set! heard '())
    (map-test/page:watch-posts! page)
    (let-values ([(x y) (place 10.0 50.0)])
      (map-test/page:drag! page x y 0 80))
    (heard! 1)
    (check-equal? 1 (length heard))
    (check-equal? '(pulled 1 2) (list-head (car heard) 3))
    (check (< (cdr (cadddr (car heard))) 49.999))
    (check-equal? 1 (map-test/page:posts page "map-drag"))
    (check (map-test/page:near? before (map-test/page:longitude page 0)))
    (check-equal? point (views:point (layout:selected-view)))))

(test "a drag of a point tells where it went, and it goes back until the plugin moves it"
  (set! heard '())
  (let-values ([(x y) (place 10.03 50.0)])
    (map-test/page:drag! page x y 0 -80)
    (heard! 1)
    (check-equal? '(point 2) (list-head (car heard) 2))
    (check (> (cdr (caddr (car heard))) 50.001))
    (let-values ([(back-x back-y) (place 10.03 50.0)])
      (test-runner:wait-until (lambda () (let-values ([(x y) (map-test/page:centre page "[data-map-point=\"2\"]")])
                                           (< (abs (- y back-y)) 1)))))))

(test "a press that does not move is a press, on a point, the line or the ground with its modifiers"
  (set! heard '())
  (let-values ([(x y) (place 10.03 50.0)])
    (map-test/page:click! page x y))
  (heard! 1)
  (let-values ([(x y) (place 10.0 50.0)])
    (map-test/page:click! page x y))
  (heard! 2)
  (let-values ([(x y) (place 10.0 50.006)])
    (map-test/page:click! page x y '("modifiers" . 8)))
  (heard! 3)
  (check-equal? '((press 2) (line 1 2)) (list-head heard 2))
  (check-equal? '(ground (shift)) (list (car (caddr heard)) (caddr (caddr heard)))))

(test "a drag of the ground still moves the map and presses nothing"
  (set! heard '())
  (let ([before (map-test/page:longitude page 0)])
    (let-values ([(x y) (place 10.0 50.006)])
      (map-test/page:drag! page x y -120 0))
    (test-runner:wait-until (lambda () (> (map-test/page:longitude page 0) (+ before 0.005))))
    (applied!)
    (check-equal? '() heard)))

(test "new lines leave the camera where the hand put it"
  (let ([longitude (map-test/page:longitude page 0)]
        [zoom (map-test/page:zoom page 0)])
    (map:set-stretches! m (list (map:stretch 1 2 #f '((9.97 . 50.0) (10.0 . 50.004) (10.03 . 50.0)))))
    (test-user:settle)
    (applied!)
    (map-test/page:settled page 0)
    (check (map-test/page:near? longitude (map-test/page:longitude page 0)))
    (check (map-test/page:near? zoom (map-test/page:zoom page 0)))))
