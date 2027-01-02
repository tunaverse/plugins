#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (web) (buffers) (document) (views)
        (layout) (editing) (hooks) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define heard '())

(define (hear . what) (set! heard (append heard (list what))))

(hooks:add! map:ground-pressed (lambda (m place mods posn name) (hear 'ground place mods)))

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

(define (drag-point-two! dx dy during)
  (set! heard '())
  (let-values ([(x y) (place 10.03 50.0)])
    (map-test/page:press! page x y)
    (map-test/page:mouse page "mouseMoved" (+ x (/ dx 2)) (+ y (/ dy 2)) '("button" . "left") '("buttons" . 1))
    (map-test/page:mouse page "mouseMoved" (+ x dx) (+ y dy) '("button" . "left") '("buttons" . 1))
    (test-runner:wait-until (lambda () (js "Boolean(document.querySelector('[data-dragged]'))")))
    (during)
    (map-test/page:release! page (+ x dx) (+ y dy)))
  (map-test/page:settled page 0)
  (applied!))

(test "a point in hand when the points change is given up"
  (drag-point-two! 40 -60
    (lambda ()
      (map:set-points! m '((9.97 50.0 "w" 2) (10.03 50.0 "e" 1)))
      (test-user:settle)
      (applied!)))
  (check-equal? '() heard)
  (map:set-points! m '((9.97 50.0 "w" 1) (10.03 50.0 "e" 2)))
  (test-user:settle)
  (applied!))

(test "a point let go off the map goes back"
  (let-values ([(x y) (place 10.03 50.0)])
    (drag-point-two! 0 (- (+ y 40)) values))
  (check-equal? '() heard)
  (let-values ([(x y) (place 10.03 50.0)] [(u v) (map-test/page:centre page "[data-map-point=\"2\"]")])
    (check (< (abs (- y v)) 1))))

(test "the line or a point let go where it was taken hold of changes nothing"
  (for-each
    (lambda (longitude)
      (set! heard '())
      (let-values ([(x y) (place longitude 50.0)])
        (map-test/page:press! page x y)
        (map-test/page:mouse page "mouseMoved" x (+ y 40) '("button" . "left") '("buttons" . 1))
        (test-runner:wait-until (lambda () (js "Boolean(document.querySelector('[data-dragged]'))")))
        (map-test/page:mouse page "mouseMoved" x y '("button" . "left") '("buttons" . 1))
        (map-test/page:release! page x y))
      (map-test/page:settled page 0)
      (applied!)
      (check-equal? '() heard))
    '(10.0 10.03)))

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

(define (keystroke! key code virtual modifiers)
  (for-each (lambda (type)
              (map-test/page:cdp page "Input.dispatchKeyEvent"
                (list (cons "type" type) (cons "key" key) (cons "code" code)
                      (cons "windowsVirtualKeyCode" virtual) (cons "modifiers" modifiers))))
            '("rawKeyDown" "keyUp")))

(define (touch! type . fingers)
  (map-test/page:cdp page "Input.dispatchTouchEvent"
    (list (cons "type" type)
          (cons "touchPoints"
                (list->vector
                  (map (lambda (finger) (list (cons "id" (car finger)) (cons "x" (inexact (cadr finger))) (cons "y" (inexact (caddr finger)))))
                       fingers))))))

(define (pin key)
  (map-test/page:centre page (format "[data-map-point=\"~a\"]" key)))

;; A made-up walk with its ends far apart, two points on top of each other
;; and one by itself, off the line.
(test "a pin has its look, and points closer than they are wide are drawn small"
  (map:set-points! m (list (map:pin 9.97 50.0 "1" 1 "West" 'first) (map:pin 10.03 50.0 "2" 2 "East" 'last)
                           (map:pin 9.99 50.0 "3" 3) (map:pin 9.9901 50.0 "4" 4) (map:pin 10.0 50.006 "5" 5)))
  (test-user:settle)
  (applied!)
  (test-runner:wait-until (lambda () (js "document.querySelectorAll('.map-pin').length === 5")))
  (check-equal? '#("first" "last" "way" "way" "way")
    (js "[1, 2, 3, 4, 5].map((key) => document.querySelector(`[data-map-point=\"${key}\"]`).dataset.look)"))
  (check-equal? '#(#f #f #t #t #f)
    (js "[1, 2, 3, 4, 5].map((key) => document.querySelector(`[data-map-point=\"${key}\"]`).hasAttribute('data-small'))")))

(test "a point is taken 13 px from its middle, past its mark, and not 17 px from it"
  (set! heard '())
  (let-values ([(x y) (pin 5)])
    (map-test/page:click! page x (- y 13))
    (heard! 1)
    (map-test/page:click! page x (- y 17))
    (heard! 2))
  (check-equal? '(press 5) (car heard))
  (check-equal? 'ground (car (cadr heard))))

(test "Escape, C-g or a second finger puts a dragged point back and tells Tuna nothing"
  (map-test/page:cdp page "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))
  (for-each
    (lambda (abandon! let-go!)
      (set! heard '())
      (map-test/page:watch-posts! page)
      (let-values ([(x y) (pin 5)])
        (abandon! x y)
        (test-runner:wait-until
          (lambda () (let-values ([(back-x back-y) (pin 5)]) (and (< (abs (- back-x x)) 1) (< (abs (- back-y y)) 1)))))
        (check-equal? 0 (js "document.querySelectorAll('[data-dragged]').length"))
        (let-go! x y))
      (applied!)
      (check-equal? '() heard)
      (check-equal? 0 (map-test/page:posts page "map-drag"))
      (check-equal? 0 (map-test/page:posts page "\"type\":\"key\"")))
    (let ([taken-away!
           (lambda (key!)
             (lambda (x y)
               (map-test/page:press! page x y)
               (map-test/page:mouse page "mouseMoved" x (- y 60) '("button" . "left") '("buttons" . 1))
               (test-runner:wait-until (lambda () (js "Boolean(document.querySelector('[data-dragged]'))")))
               (key!)))])
      (list (taken-away! (lambda () (keystroke! "Escape" "Escape" 27 0)))
            (taken-away! (lambda () (keystroke! "g" "KeyG" 71 2)))
            (lambda (x y)
              (touch! "touchStart" (list 1 x y))
              (touch! "touchMove" (list 1 x (- y 30)))
              (touch! "touchMove" (list 1 x (- y 60)))
              (test-runner:wait-until (lambda () (js "Boolean(document.querySelector('[data-dragged]'))")))
              (touch! "touchStart" (list 1 x (- y 60)) (list 2 (+ x 120) y)))))
    (let ([button-up (lambda (x y) (map-test/page:release! page x (- y 60)))])
      (list button-up button-up (lambda (x y) (touch! "touchEnd"))))))
