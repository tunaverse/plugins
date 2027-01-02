#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (options) (brouter) (codicons) (design-tokens)
        (buffers) (views) (layout) (minibuffer) (command-picker) (echo-area) (map) (routes) (routes model) (routes page)
        (routes-test server))

(define server (start-stand-in))
(options:set! brouter:server-address (stand-in-url server))
(options:set! routes/terrain:address (string-append (stand-in-url server) "/terrain/{z}/{x}/{y}.png"))
(options:set! routes/search:address (string-append (stand-in-url server) "/"))

(define (field key alist) (cdr (assq key alist)))
(define (positions) (map (lambda (p) (field 'position p)) (routes/model:points)))

(define a '(-105.28 . 40.015))
(define b '(-105.29 . 40.03))
(define c '(-105.27 . 40.035))

;; The background map is stood in for, so no test uses the network.
(define stand-in-ground
  "{ const real = window.fetch;
     window.fetch = (address, options) => {
       if (!String(address?.url ?? address).startsWith('https://tiles.openfreemap.org/')) return real(address, options);
       const style = { version: 8, sources: {}, layers: [], glyphs: 'https://tiles.openfreemap.org/{fontstack}/{range}.pbf' };
       return Promise.resolve(new Response(JSON.stringify(style)));
     }; }")

(define page (test-browser:open (page-options [width 1440] [height 900]) stand-in-ground))

(define (cdp method parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(cdp "Network.setBlockedURLs" (list (cons "urls" (vector "*openfreemap*" "*arcgisonline*"))))

(define (result alist name)
  (cond [(assoc name alist) => cdr] [else #f]))

(define (js expression)
  (let ([answer (cdp "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t) (cons "awaitPromise" #t)))])
    (when (result answer "exceptionDetails")
      (error 'js "the page raised" expression (result answer "exceptionDetails")))
    (result (result answer "result") "value")))

(define (wait expression)
  (test-runner:wait-until (lambda () (eq? #t (js expression)))))

(define (applied!)
  (test-user:settle)
  (test-browser:wait-for-applied page))

(define (center expression)
  (let ([at (js (format "(() => { const b = (~a).getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2]; })()" expression))])
    (values (vector-ref at 0) (vector-ref at 1))))

(define (pin n) (center (format "document.querySelector('.map-pin[aria-label=\"Point ~a\"]')" n)))

(define (row n) (center (format "document.querySelectorAll('.routes-points li .routes-name')[~a]" (- n 1))))

(define (mouse type x y button buttons)
  (cdp "Input.dispatchMouseEvent"
    (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y)) (cons "button" button)
          (cons "buttons" buttons) (cons "clickCount" 1))))

(define (move! x y held) (mouse "mouseMoved" x y (if held "left" "none") (if held 1 0)))
(define (down! x y) (move! x y #f) (mouse "mousePressed" x y "left" 1))
(define (up! x y) (mouse "mouseReleased" x y "left" 0))
(define (drawn!)
  (applied!)
  (wait "Boolean(document.querySelector('tuna-map .maplibregl-canvas')) && document.querySelectorAll('.map-pin').length >= 2")
  ;; A pin is drawn before the camera has reached it.
  (wait "(async () => {
           const at = () => JSON.stringify([...document.querySelectorAll('.map-pin')].map((e) => e.getBoundingClientRect()));
           for (let last = at(); ; ) {
             await new Promise((done) => setTimeout(done, 300));
             if (at() === last) return true;
             last = at();
           }
         })()"))

(define (plan! . points)
  (routes/model:plan! points 'hiking)
  (routes/model:wait)
  (wait (format "document.querySelectorAll('.routes-points li').length === ~a" (length points)))
  (drawn!))

(routes/model:plan! (list a b) 'hiking)
(routes/model:wait)

(test-browser:press! page "M-x")
(test-browser:type! page "routes:plan")
(test-browser:press! page "RET")

(define (lift-row! from to)
  (let-values ([(x y) (row from)] [(u v) (row to)])
    (down! x y)
    (move! x (+ y 20) #t)
    (move! x v #t)
    (wait "Boolean(document.querySelector('.routes-points li[data-lifted]'))")
    (values x v)))

(define (dropped!)
  (wait "!document.querySelector('.routes-points li[data-lifted]')"))

;; Whether every pin is inside the map.
(define (pins-in-view?)
  (js "(() => { const m = document.querySelector('tuna-map').getBoundingClientRect();
         return [...document.querySelectorAll('tuna-map .map-pin')].every((e) => {
           const r = e.getBoundingClientRect(), x = r.x + r.width / 2, y = r.y + r.height / 2;
           return x > m.left && x < m.right && y > m.top && y < m.bottom; }); })()"))

;; The view the page last told of, once its pins have stopped.
(define (view!)
  (drawn!)
  (map:camera (routes/page:the-map)))

(define (zoom-to! at zoom)
  (map:set-camera! (routes/page:the-map) (car at) (cdr at) zoom)
  (test-runner:wait-until
    (lambda ()
      (let ([view (map:camera (routes/page:the-map))])
        (and (< (abs (- (vector-ref view 2) zoom)) 0.01)
             (< (abs (- (vector-ref view 0) (car at))) 1e-4)
             (< (abs (- (vector-ref view 1) (cdr at))) 1e-4)))))
  (applied!))

(define (centred? view at)
  (and (< (abs (- (vector-ref view 0) (car at))) 1e-4) (< (abs (- (vector-ref view 1) (cdr at))) 1e-4)))

(define (key! key)
  (test-browser:press! page key)
  (routes/model:wait)
  (applied!))

(test "no edit moves or zooms the map, though other points are out of view"
  (plan! a b c)
  (zoom-to! a 17)
  (check (not (pins-in-view?)))
  (let ([view (view!)])
    (define (unmoved edit! points)
      (edit!)
      (routes/model:wait)
      (applied!)
      (wait (format "document.querySelectorAll('.routes-points li').length === ~a" points))
      (when (>= points 2)
        (drawn!))
      ;; Not to the last bit, which a map shorter for a moment does not keep.
      (let ([now (map:camera (routes/page:the-map))])
        (check (centred? now (cons (vector-ref view 0) (vector-ref view 1))))
        (check-equal? (vector-ref view 2) (vector-ref now 2))))
    (let-values ([(x y) (center "document.querySelector('tuna-map')")])
      ;; Adding with Alt, dragging that point, and the line out of pin 1.
      (unmoved (lambda ()
                 (for-each (lambda (type held)
                             (cdp "Input.dispatchMouseEvent"
                               (list (cons "type" type) (cons "x" (+ x 250.0)) (cons "y" (inexact y)) (cons "button" "left")
                                     (cons "buttons" held) (cons "clickCount" 1) (cons "modifiers" 1))))
                   '("mousePressed" "mouseReleased") '(1 0)))
        4)
      (let ([before (positions)])
        (let-values ([(u v) (pin 4)])
          (unmoved (lambda ()
                     (down! u v)
                     (move! (+ u 20) (+ v 20) #t)
                     (move! (+ u 40) (+ v 40) #t)
                     (up! (+ u 40) (+ v 40))
                     (test-runner:wait-until (lambda () (not (equal? before (positions))))))
            4))))
    (let-values ([(x y) (pin 1)])
      ;; Along the line to the second point.
      (let ([u (- x 90)] [v (- y 178)])
        (unmoved (lambda ()
                   (down! u v)
                   (move! (+ u 20) v #t)
                   (move! (+ u 40) v #t)
                   (up! (+ u 40) v)
                   (test-runner:wait-until (lambda () (= 5 (length (positions))))))
          5)))
    (unmoved (lambda ()
               (let-values ([(x y) (lift-row! 2 3)])
                 (up! x y)
                 (dropped!)))
      5)
    ;; Each of these changes which point is selected, to one out of view.
    (routes/page:select! 2)
    (unmoved (lambda () (key! "M-<down>")) 5)
    (routes/page:select! 4)
    (unmoved (lambda () (key! "d")) 4)
    (unmoved (lambda () (key! "C-/")) 5)
    (unmoved (lambda () (key! "C-?")) 4)
    (unmoved (lambda () (key! "r")) 4)
    (unmoved (lambda () (key! "l")) 5)
    (routes/page:select! 1)
    (unmoved (lambda () (key! "s")) 5)
    ;; Every point gone, and back, which was once fitted as a route elsewhere.
    (unmoved (lambda () (routes/model:clear!)) 0)
    (unmoved (lambda () (routes/model:undo!)) 5)))

(define (search-add! text)
  (test-browser:press! page "C-g")
  (test-browser:press! page "/")
  (test-browser:type! page text)
  (wait "document.querySelectorAll('.routes-found li').length > 0")
  (applied!)
  (test-browser:press! page "RET")
  (routes/model:wait)
  (applied!))

(test "a place that arrives out of view is panned to at the same zoom, and one in view moves nothing"
  (plan! a b)
  (zoom-to! a 15)
  (let ([view (view!)])
    (search-add! "40.0151, -105.2801")
    (check-equal? 3 (length (positions)))
    (check-equal? view (view!)))
  (search-add! "40.06, -105.25")
  (test-runner:wait-until (lambda () (centred? (map:camera (routes/page:the-map)) '(-105.25 . 40.06))))
  (check (< (abs (- 15 (vector-ref (view!) 2))) 0.01))
  ;; The camera follows the pan, so a zoom does not go back.
  (key! "+")
  (drawn!)
  (check (centred? (view!) '(-105.25 . 40.06))))

(test "the device's place, added as a point, pans only when out of view"
  (plan! a b)
  (zoom-to! a 15)
  (let ([at! (lambda (place)
               (js (format "navigator.geolocation.getCurrentPosition = (ok) => ok({ coords: { longitude: ~a, latitude: ~a, accuracy: 5 } })"
                     (car place) (cdr place)))
               (let ([n (length (positions))])
                 (key! "G")
                 (test-runner:wait-until (lambda () (= (+ n 1) (length (positions)))))
                 (routes/model:wait)
                 (applied!)))]
        [view (view!)])
    (at! '(-105.2801 . 40.0151))
    (check-equal? view (view!))
    (at! '(-105.25 . 40.06))
    (test-runner:wait-until (lambda () (centred? (map:camera (routes/page:the-map)) '(-105.25 . 40.06))))
    (check (< (abs (- 15 (vector-ref (view!) 2))) 0.01))))

(test "the first place found is gone to from far out, and from close by moves only when out of view"
  (plan! a b)
  (routes/model:clear!)
  (wait "document.querySelectorAll('.routes-points li').length === 0")
  (applied!)
  (zoom-to! a 5)
  (search-add! "40.06, -105.25")
  (test-runner:wait-until (lambda () (< (abs (- 13 (vector-ref (map:camera (routes/page:the-map)) 2))) 0.01)))
  (check (centred? (map:camera (routes/page:the-map)) '(-105.25 . 40.06)))
  (routes/model:clear!)
  (wait "document.querySelectorAll('.routes-points li').length === 0")
  (applied!)
  (zoom-to! a 14)
  (let ([view (map:camera (routes/page:the-map))])
    (search-add! "40.0151, -105.2801")
    (applied!)
    (check-equal? view (map:camera (routes/page:the-map)))))

(test "opening a route and the whole-map button fit it, and turning to a point pans to it"
  (plan! a b c)
  (zoom-to! a 17)
  (routes/page:select! #f)
  (key! "C-g")
  (key! "<down>")
  (key! "<down>")
  (test-runner:wait-until (lambda () (centred? (map:camera (routes/page:the-map)) b)))
  (check (< (abs (- 17 (vector-ref (view!) 2))) 0.01))
  (key! "0")
  (drawn!)
  (check (pins-in-view?))
  (zoom-to! a 17)
  (test-browser:press! page "M-x")
  (test-browser:type! page "routes:plan")
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (< (vector-ref (map:camera (routes/page:the-map)) 2) 16)))
  (drawn!)
  (check (pins-in-view?)))

(test "a page opened after the route was cleared shows where the map was"
  (plan! a b c)
  (routes/model:clear!)
  (wait "document.querySelectorAll('.routes-points li').length === 0")
  (applied!)
  ;; A camera that says to fit would show the world, with nothing to fit.
  (check (> (js "JSON.parse(document.querySelector('tuna-map').getAttribute('camera')).zoom ?? 0") 10)))
