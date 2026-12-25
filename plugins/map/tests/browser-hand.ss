#!tuna
(import (tuna) (test) (test-runner) (test-browser) (cdp) (cdp page) (web) (buffers) (document) (views) (layout)
        (keys) (editing) (options) (tables) (design-tokens) (ui) (map) (map-test) (map-test page))

(define-values (b m) (map-test:show!))

(define view (layout:selected-view))

(define page (map-test/page:open-map-page))

(define (js expression) (map-test/page:js page expression))

(define (applied!)
  (test-browser:wait-for-applied page))

(define (wait expression) (map-test/page:wait page expression))

(define (zoom) (map-test/page:zoom page 0))

(define (longitude) (map-test/page:longitude page 0))

(define (inside)
  (map-test/page:centre page "tuna-map .map-canvas"))

(test "the map is drawn"
  (applied!)
  (map-test/page:wait-for-maps page 1))

(test "a click selects the view and puts point at the map, and keeps the focus where it was"
  (views:set-point! view 1)
  (applied!)
  (map-test/page:watch-posts! page)
  (js "window.focused = document.activeElement; true")
  (let-values ([(x y) (inside)])
    (map-test/page:click! page x y))
  (test-runner:wait-until (lambda () (= (views:point view) (map-test:atom-position b))))
  (applied!)
  (check-equal? 1 (map-test/page:posts page "\"action\":\"down\""))
  (check-equal? 1 (map-test/page:posts page "\"action\":\"up\""))
  (check-equal? #t (js "document.activeElement === window.focused")))

(test "a Shift click on the map keeps its modifier, so it sets the region as in text"
  (views:set-point! view 1)
  (applied!)
  (let-values ([(x y) (inside)])
    (map-test/page:click! page x y '("modifiers" . 8)))
  (test-runner:wait-until (lambda () (and (= (views:point view) (map-test:atom-position b)) (eqv? 1 (views:mark view))))))

(test "a right or a middle press on the map is views', as in text, and one on a link is the browser's"
  (views:set-point! view 1)
  (applied!)
  (let-values ([(x y) (inside)])
    (map-test/page:other-click! page x y "right" 2)
    (test-runner:wait-until (lambda () (and (= (views:point view) (map-test:atom-position b)) (eqv? 1 (views:mark view)))))
    (applied!)
    (let ([before (document:length (buffers:document b))])
      (map-test/page:other-click! page x y "middle" 4)
      (test-runner:wait-until (lambda () (> (document:length (buffers:document b)) before)))))
  (applied!)
  (map-test/page:watch-posts! page)
  (let-values ([(x y) (map-test/page:centre page ".maplibregl-ctrl-attrib a")])
    (map-test/page:other-click! page x y "right" 2))
  (views:set-point! view 1)
  (let-values ([(x y) (inside)])
    (map-test/page:click! page x y))
  (test-runner:wait-until (lambda () (= 1 (map-test/page:posts page "\"action\":\"up\""))))
  (test-runner:wait-until (lambda () (= (views:point view) (map-test:atom-position b))))
  (check-equal? 0 (map-test/page:posts page "\"button\":3")))

(test "a drag moves the map and presses nothing in the buffer, and leaves point and the region"
  (views:set-point! view 1)
  (applied!)
  (map-test/page:watch-posts! page)
  (let ([before (longitude)])
    (let-values ([(x y) (inside)])
      (map-test/page:drag! page x y -120 0))
    (test-runner:wait-until (lambda () (> (longitude) (+ before 0.005)))))
  (applied!)
  (check-equal? 0 (map-test/page:posts page "\"type\":\"pointer\""))
  (check-equal? 1 (views:point view))
  (check-equal? #f (views:mark view)))

(test "a double click zooms in and clicks once"
  (map-test/page:watch-posts! page)
  (let ([before (zoom)])
    (let-values ([(x y) (inside)])
      (map-test/page:double-click! page x y))
    (test-runner:wait-until (lambda () (map-test/page:near? (+ before 1) (zoom)))))
  (applied!)
  (check-equal? 1 (map-test/page:posts page "\"action\":\"down\"")))

(test "with point at the map, + zooms in, - out and 0 fits, though the map was clicked"
  (let-values ([(x y) (inside)])
    (map-test/page:click! page x y))
  (test-runner:wait-until (lambda () (= (views:point view) (map-test:atom-position b))))
  (test-browser:press! page "0")
  (test-runner:wait-until (lambda () (map-test/page:near? 10.0 (longitude))))
  (let ([fitted (map-test/page:settled page 0)])
    (test-browser:press! page "+")
    (test-runner:wait-until (lambda () (map-test/page:near? (+ fitted 1) (zoom))))
    (test-browser:press! page "- -")
    (test-runner:wait-until (lambda () (map-test/page:near? (- fitted 1) (zoom))))
    (test-browser:press! page "0")
    (test-runner:wait-until (lambda () (map-test/page:near? fitted (zoom))))))

(define other (map-test/page:open-map-page))

(define (other-zoom) (map-test/page:zoom other 0))

(test "another page takes the camera the hand left, and a command's"
  (test-browser:wait-for-applied other)
  (map-test/page:wait-for-maps other 1)
  (let-values ([(x y) (inside)])
    (map-test/page:drag! page x y 100 0))
  (test-runner:wait-until
    (lambda ()
      (and (map-test/page:near? (longitude) (map-test/page:longitude other 0))
           (map-test/page:near? (zoom) (other-zoom)))))
  (test-browser:press! page "0")
  (test-runner:wait-until
    (lambda () (and (map-test/page:near? 10.0 (longitude)) (map-test/page:near? 10.0 (map-test/page:longitude other 0))))))

(test "the pointer over a track raises the nearest point's index, and off it null"
  (test-browser:press! page "0")
  (map-test/page:settled page 0)
  (js "window.pointed = []; document.addEventListener('map-pointer', (e) => window.pointed.push(e.detail)); true")
  ;; The track's point 50 is at the top of its loop, over its middle.
  (let ([at (js "(() => { const h = document.querySelector('tuna-map');
                   const at = (text) => { const b = [...h.querySelectorAll('.map-point')].find((e) => e.textContent === text).getBoundingClientRect();
                                          return [b.x + b.width / 2, b.y + b.height / 2]; };
                   const west = at('w'), scale = (at('e')[0] - west[0]) / 0.06;
                   return [west[0] + 0.03 * scale, west[1] - 0.012 * scale / Math.cos(50 * Math.PI / 180)]; })()")])
    (map-test/page:mouse page "mouseMoved" (vector-ref at 0) (vector-ref at 1))
    (wait "window.pointed.at(-1) === 50")
    (map-test/page:mouse page "mouseMoved" (vector-ref at 0) (+ (vector-ref at 1) 40))
    (wait "window.pointed.at(-1) === null")))

(test "the wheel scrolls the view over the map, and with Control zooms every page's map by one notch"
  (test-browser:press! page "0")
  (buffers:insert! b (- (document:length (buffers:document b)) 1) (make-string 60 #\newline))
  (applied!)
  (let ([before (map-test/page:settled page 0)]
        [top (lambda () (js "document.querySelector('tuna-map').getBoundingClientRect().y"))])
    (let ([at (top)])
      (let-values ([(x y) (inside)])
        (map-test/page:wheel! page x y 40 #f))
      (test-runner:wait-until (lambda () (< (top) (- at 20))))
      (check (map-test/page:near? before (zoom))))
    (applied!)
    (let-values ([(x y) (inside)])
      (map-test/page:wheel! page x y -200 #t))
    (test-runner:wait-until (lambda () (> (zoom) (+ before 0.2))))
    (let ([zoomed (map-test/page:settled page 0)])
      (test-runner:wait-until (lambda () (map-test/page:near? zoomed (other-zoom)))))))

(define (camera-zoom) (js "JSON.parse(document.querySelector('tuna-map').getAttribute('camera')).zoom"))

(test "in a map lower than the world a hand zooms out no further than to the whole of it"
  (js "document.head.appendChild(document.createElement('style')).textContent = 'tuna-map { --map-block-size: 200px !important; }'; true")
  (wait "document.querySelector('tuna-map').getBoundingClientRect().height <= 202")
  (check-equal? '()
    (test-runner:reports-during
      (lambda ()
        (test-browser:press! page (apply string-append "-" (map (lambda (i) " -") (iota 20))))
        (test-browser:press! page "+")
        (test-runner:wait-until (lambda () (= 1 (camera-zoom))))
        (applied!)
        (let-values ([(x y) (inside)])
          (for-each (lambda (i) (map-test/page:wheel! page x y 400 #t)) (iota 20)))
        (test-runner:wait-until (lambda () (= 0 (camera-zoom))) (lambda () (camera-zoom)))))))
