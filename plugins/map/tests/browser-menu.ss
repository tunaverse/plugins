#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (hooks) (timers) (views) (commands) (editing) (transient)
        (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define heard '())

(define posns '())

(define (hear posn . what)
  (set! heard (append heard (list what)))
  (set! posns (append posns (list (and posn (views:posn-window posn))))))

(define (forget!)
  (set! heard '())
  (set! posns '()))

(commands:define-command (choose) "Does nothing." (void))

(transient:define-menu point-menu "A menu." (title "A point"))

(transient:add! point-menu #f (transient:command "n" "Name and note" choose))

(define menus? #f)

(hooks:add! map:menu-asked
  (lambda (m what place posn name)
    (hear posn 'menu what)
    (when menus?
      (transient:call-at posn (lambda () (transient:show! point-menu))))))

(hooks:add! map:ground-pressed (lambda (m place mods posn name) (hear posn 'ground mods)))

(hooks:add! map:line-pressed (lambda (m from to place mods posn) (hear posn 'line mods)))

(hooks:add! map:point-pressed (lambda (m key posn) (hear posn 'point key)))

(map:set-tracks! m '())

(map:set-points! m '((9.97 50.0 "w" 1) (10.03 50.0 "e" 2)))

(map:set-stretches! m (list (map:stretch 1 2 #f '((9.97 . 50.0) (10.03 . 50.0)))))

(map:set-gestures! m '(press drag menu))

(map:set-buttons! m '(ground))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (applied!) (test-browser:wait-for-applied page))

(define (pause)
  (timers:sleep 0.8)
  (applied!))

;; The line is hit once it has been fetched, which the handle under the
;; pointer tells.
(applied!)
(map-test/page:wait-for-maps page 1)
(map-test/page:settled page 0)

(define (place longitude latitude)
  (let-values ([(x y) (map-test/page:place page longitude latitude)])
    (cons (exact (round x)) (exact (round y)))))

(define on-point (place 10.03 50.0))

;; Nine pixels of longitude, taken while the labels place is read from are drawn.
(define nine-pixels (/ (* 9 0.06) (- (car on-point) (car (place 9.97 50.0)))))

(define on-line (place 10.0 50.0))

(define on-ground (place 10.0 50.006))

(define (right-click! at) (map-test/page:other-click! page (car at) (cdr at) "right" 2))

(define (heard! n)
  (test-runner:wait-until (lambda () (>= (length heard) n)) (lambda () heard))
  (applied!))

(test "a right press tells what is under it, a point, the line or the ground, and where the pointer was"
  (test-runner:wait-until
    (lambda ()
      (map-test/page:mouse page "mouseMoved" (+ (car on-line) 1) (cdr on-line))
      (map-test/page:mouse page "mouseMoved" (car on-line) (cdr on-line))
      (js "Boolean(document.querySelector('.map-handle'))")))
  (forget!)
  (for-each (lambda (at n) (right-click! at) (heard! n)) (list on-point on-line on-ground) '(1 2 3))
  (pause)
  (check-equal? '((menu (point 2)) (menu (line 1 2)) (menu (ground))) heard)
  (check-equal? (list on-point on-line on-ground) posns))

(test "a left click tells the same three apart, with the posn and whether Alt was held"
  (forget!)
  (for-each
    (lambda (at n . modifiers)
      (apply map-test/page:click! page (car at) (cdr at) modifiers)
      (heard! n))
    (list on-point on-line on-ground)
    '(1 2 3))
  (map-test/page:click! page (car on-ground) (cdr on-ground) '("modifiers" . 1))
  (heard! 4)
  (map-test/page:click! page (car on-line) (cdr on-line) '("modifiers" . 1))
  (heard! 5)
  (pause)
  (check-equal? '((point 2) (line ()) (ground ()) (ground (alt)) (line (alt))) heard)
  (check-equal? (list on-point on-line on-ground on-ground on-line) posns))

(define (pin-centre key)
  (let-values ([(x y) (map-test/page:centre page (format ".map-pin[data-map-point=\"~a\"]" key))])
    (cons (exact (round x)) (exact (round y)))))

(test "of pins that stand close a right press means the nearest, as a left one does"
  (map:set-points! m (list (map:pin 10.03 50.0 "w" 1)
                           (map:pin (+ 10.03 nine-pixels) 50.0 "e" 2)))
  (applied!)
  (pause)
  (forget!)
  (let ([first (pin-centre 1)] [second (pin-centre 2)])
    ;; Close enough that the second lies over the first's middle.
    (check (< 2 (- (car second) (car first)) 12))
    (right-click! first)
    (heard! 1)
    (check-equal? '((menu (point 1))) heard))
  (map:set-points! m '((9.97 50.0 "w" 1) (10.03 50.0 "e" 2)))
  (applied!))

(define (finger! type at)
  (test-browser:call
    (lambda ()
      (cdp-call (page-session page) "Input.dispatchTouchEvent"
        (list (cons "type" type)
              (cons "touchPoints"
                (if (equal? type "touchEnd")
                    (vector)
                    (vector (list (cons "x" (car at)) (cons "y" (cdr at)) (cons "id" 1))))))))))

(define (hold! at)
  (finger! "touchStart" at)
  (pause)
  (finger! "touchEnd" at)
  (pause))

(define (button-centre)
  (let ([v (js "(() => { const r = document.querySelector('.map-switches button[data-ground=aerial]').getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2]; })()")])
    (cons (vector-ref v 0) (vector-ref v 1))))

(test "a finger held still is a right press on a point, the line and the ground, and no other press"
  (test-browser:emulate-touch! page)
  (for-each
    (lambda (at what)
      (forget!)
      (hold! at)
      (check-equal? (list (list 'menu what)) heard)
      (check-equal? (list at) posns))
    (list on-point on-line on-ground)
    '((point 2) (line 1 2) (ground))))

(test "a finger held on a switch of the map is no right press"
  (forget!)
  (hold! (button-centre))
  (check-equal? '() heard)
  (map:set-ground! m 'streets)
  (applied!))

(define (popups)
  (test-browser:call (lambda () (page-query page ".float-child"))))

(define (menu-corner)
  (let ([found (popups)])
    (and (= 1 (length found))
         (let ([r (test-browser:call (lambda () (element-box (car found))))])
           (cons (exact (round (rectangle-x r))) (exact (round (rectangle-y r))))))))

(define (await-menu-at at)
  (test-runner:wait-until
    (lambda ()
      (applied!)
      (let ([c (menu-corner)])
        (and c (<= (abs (- (car c) (car at))) 1) (<= (abs (- (cdr c) (cdr at))) 1))))
    menu-corner))

(test "a finger's menu opens at the pointer, and a press elsewhere on the map leaves one menu or none"
  (set! menus? #t)
  (forget!)
  (hold! on-ground)
  (await-menu-at on-ground)
  (let ([elsewhere (place 9.985 50.006)])
    (right-click! elsewhere)
    (await-menu-at elsewhere))
  (forget!)
  ;; Above the open menu, which starts where the last press was.
  (map-test/page:click! page (car on-ground) (- (cdr on-ground) 20))
  (heard! 1)
  (test-runner:wait-until (lambda () (applied!) (null? (popups))))
  (check-equal? '((ground ())) heard)
  (set! menus? #f))

(test "a map that takes no menu tells of none"
  (map:set-gestures! m '(press drag))
  (applied!)
  (forget!)
  (right-click! on-ground)
  (hold! on-ground)
  (check (for-all (lambda (what) (not (eq? (car what) 'menu))) heard)))
