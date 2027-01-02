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
(define (click-at! x y) (down! x y) (up! x y))

(define (right-click-at! x y)
  (move! x y #f)
  (mouse "mousePressed" x y "right" 2)
  (mouse "mouseReleased" x y "right" 0))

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

(define (menu-opens! text)
  (wait (format "Boolean(document.querySelector('.transient-menu')?.textContent.includes('~a'))" text))
  (applied!))

(define (menu-closed!)
  (wait "!document.querySelector('.transient-menu')")
  (applied!))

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

(test "a right press on a button runs nothing, and on a row opens its menu"
  (plan! a b c)
  (let ([before (positions)])
    (for-each
      (lambda (label)
        (let-values ([(x y) (center (format "[...document.querySelectorAll('tuna-routes button')].find((e) => e.textContent.trim().startsWith('~a'))" label))])
          (right-click-at! x y)
          (applied!)
          (check-equal? before (positions))))
      '("Reverse" "Close the loop" "Out and back"))
    (let-values ([(x y) (row 2)])
      (right-click-at! x y))
    (menu-opens! "Delete")
    (check-equal? 1 (routes/page:selected))
    (test-browser:press! page "C-g")
    (menu-closed!)))

(test "a route that returns already cannot go out and back again"
  (plan! a b c)
  (routes/model:out-and-back!)
  (routes/model:wait)
  (let ([there-and-back (positions)])
    (check-equal? 5 (length there-and-back))
    (wait "[...document.querySelectorAll('tuna-routes button')].find((e) => e.textContent.trim() === 'Out and back').disabled")
    (routes/model:out-and-back!)
    (routes/model:wait)
    (check-equal? there-and-back (positions))))

(define (lift-row! from to)
  (let-values ([(x y) (row from)] [(u v) (row to)])
    (down! x y)
    (move! x (+ y 20) #t)
    (move! x v #t)
    (wait "Boolean(document.querySelector('.routes-points li[data-lifted]'))")
    (values x v)))

(define (dropped!)
  (wait "!document.querySelector('.routes-points li[data-lifted]')"))

(test "a row's drag whose release was lost outside the window changes nothing"
  (plan! a b c)
  (let ([before (positions)])
    (let-values ([(x y) (lift-row! 1 3)])
      (move! x (+ y 2) #f)
      (dropped!)
      (let-values ([(u v) (center "document.querySelector('tuna-routes h1')")])
        (click-at! u v)))
    (applied!)
    (check-equal? before (positions))))

(test "the map does not move when a question opens under it or closes"
  (plan! a b c)
  (let ([at (lambda () (let-values ([(x y) (pin 2)]) (list (round x) (round y))))]
        [height (lambda () (js "document.querySelector('tuna-map').clientHeight"))])
    (let ([before (at)] [tall (height)])
      (test-browser:press! page "C-c C-k")
      (test-runner:wait-until (lambda () (< (height) tall)))
      (drawn!)
      (check-equal? before (at))
      (test-browser:press! page "C-g")
      (test-runner:wait-until (lambda () (= (height) tall)))
      (drawn!)
      (check-equal? before (at)))))

(test "a point let go on the buttons over the map goes back"
  (plan! a b c)
  (let-values ([(x y) (pin 2)] [(u v) (center "document.querySelector('.map-controls button')")])
    (down! x y)
    (move! x (- y 20) #t)
    (move! u v #t)
    (up! u v))
  (applied!)
  (routes/model:wait)
  (check-equal? (list a b c) (positions)))

(test "a row let go over the map goes back"
  (plan! a b c)
  (let-values ([(x y) (lift-row! 1 3)] [(u v) (center "document.querySelector('tuna-map')")])
    (move! u v #t)
    (up! u v)
    (dropped!))
  (applied!)
  (check-equal? (list a b c) (positions)))

(test "a pin in hand when the route changes elsewhere moves no point"
  (plan! a b c)
  (let-values ([(x y) (pin 2)])
    (down! x y)
    (move! (+ x 30) (+ y 30) #t)
    (move! (+ x 60) (+ y 60) #t)
    (wait "Boolean(document.querySelector('.map-pin[data-dragged]'))")
    (routes/model:delete-point! 0)
    (routes/model:wait)
    (wait "document.querySelectorAll('.routes-points li').length === 2")
    (up! (+ x 60) (+ y 60)))
  (applied!)
  (check-equal? (list b c) (positions)))

(test "a row in hand when the route changes elsewhere moves no point"
  (plan! a b c)
  (let-values ([(x y) (lift-row! 1 2)])
    (routes/model:delete-point! 2)
    (routes/model:wait)
    (wait "document.querySelectorAll('.routes-points li').length === 2")
    (up! x y))
  (applied!)
  (check-equal? (list a b) (positions)))

(test "a row dropped in another browser closes the menu of the point it moves"
  (plan! a b c)
  (let-values ([(x y) (row 1)])
    (click-at! x y))
  (menu-opens! "Delete")
  (js "import('tuna').then((tuna) => tuna.event({ type: 'routes-reorder', from: 0, to: 2 }))")
  (test-runner:wait-until (lambda () (equal? (list b c a) (positions))))
  (menu-closed!))

(define (press-choice! label)
  (let-values ([(x y) (center (format "[...document.querySelectorAll('.routes-form .routes-seg button')].find((e) => e.textContent.includes('~a'))" label))])
    (click-at! x y))
  (routes/model:wait)
  (applied!))

(test "a choice with its tick is as wide as its words"
  (plan! a b c)
  (test-browser:press! page "o")
  (wait "Boolean(document.querySelector('.routes-form'))")
  (applied!)
  (press-choice! "Signed routes")
  (press-choice! "Steps")
  (wait "document.querySelectorAll('.routes-form [aria-pressed=\"true\"] [data-icon-set]').length === 2")
  (check (js "[...document.querySelectorAll('.routes-form .routes-seg button')].every((b) => b.scrollWidth <= b.clientWidth)"))
  (press-choice! "Signed routes")
  (press-choice! "Steps")
  (test-browser:press! page "o")
  (wait "!document.querySelector('.routes-form')"))

(define (field-box n) (format "document.querySelectorAll('.routes-card')[0].closest('.ui-form').querySelectorAll('.ui-form-input')[~a]" n))

;; Just inside the start of the field's text.
(define (click-field-start! n)
  (let ([at (js (format "(() => { const b = (~a).getBoundingClientRect(); return [b.x + 1, b.y + Math.min(b.height / 2, 10)]; })()" (field-box n)))])
    (click-at! (vector-ref at 0) (vector-ref at 1)))
  (applied!))

(define (field-shows! n text)
  (wait (format "(~a)?.textContent.includes('~a')" (field-box n) text))
  (applied!))

(test "a click places the caret in the name card's Name and in its Note, also after a click elsewhere"
  (plan! a b c)
  (routes/model:name-point! 0 "Royal Arch")
  (routes/page:select! 0)
  (applied!)
  (test-browser:press! page "n")
  (wait "Boolean(document.querySelector('.routes-card'))")
  (applied!)
  (click-field-start! 0)
  (test-browser:type! page "The ")
  (field-shows! 0 "The Royal Arch")
  (click-field-start! 1)
  (test-browser:type! page "water")
  (field-shows! 1 "water")
  (let-values ([(x y) (center "document.querySelector('tuna-routes h1')")])
    (click-at! x y))
  (applied!)
  (click-field-start! 0)
  (test-browser:type! page "Old ")
  (field-shows! 0 "Old The Royal Arch")
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (equal? "Old The Royal Arch" (field 'name (car (routes/model:points))))))
  (check-equal? "water" (field 'note (car (routes/model:points)))))

(test "a press on the map that closes a point's menu adds no point, with one-click adding or without"
  (plan! a b c)
  (for-each
    (lambda (one-click?)
      (unless (eq? one-click? (routes/page:one-click?))
        (test-browser:press! page "A")
        (applied!))
      (let-values ([(x y) (pin 2)])
        (right-click-at! x y))
      (menu-opens! "Delete")
      (let-values ([(x y) (center "document.querySelector('tuna-map')")])
        (click-at! (+ x 300) y))
      (menu-closed!)
      (routes/model:wait)
      (applied!)
      (check-equal? (list a b c) (positions)))
    '(#t #f)))

(test "marking every pin of a loop and deleting asks first, as the route would be left empty"
  (plan! a b c)
  (routes/model:close-loop!)
  (routes/model:wait)
  (wait "document.querySelectorAll('.routes-points li').length === 4")
  (drawn!)
  (routes/page:select! 0)
  (test-browser:press! page "m")
  (test-browser:press! page "m")
  (test-browser:press! page "m")
  (applied!)
  (test-browser:press! page "d")
  (wait "document.body.textContent.includes('Delete all 3 points?')")
  (test-browser:press! page "n")
  (applied!)
  (check-equal? 4 (length (positions))))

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

(test "the selection stays with its point as the route changes about it"
  (plan! a b c)
  (routes/page:select! 2)
  (applied!)
  (for-each
    (lambda (change! index)
      (change!)
      (routes/model:wait)
      (applied!)
      (check-equal? index (routes/page:selected)))
    (list (lambda () (routes/model:insert-point! '(-105.285 . 40.02) #f 0))
          (lambda () (routes/model:delete-point! 0))
          (lambda () (test-browser:press! page "M-<up>"))
          (lambda () (routes/model:undo!)))
    '(3 2 1 2)))

(test "deleting the saved route that is planned, or looked at, leaves a draft on the page"
  (define (heading-says text)
    (wait (format "document.querySelector('tuna-routes .routes-head p')?.textContent === '~a'" text)))
  (plan! a b c)
  (let ([id (routes/model:save!)])
    (heading-says "Saved")
    (routes/model:delete! id)
    (heading-says "Draft, kept as you go"))
  (let ([id (routes/model:save!)])
    (routes/page:show! id)
    (wait "document.querySelector('tuna-routes .routes-head p')?.textContent.startsWith('Saved on')")
    (routes/model:delete! id)
    (heading-says "Draft, kept as you go")
    (check-equal? #f (routes/page:viewing))))

(test "the search field stays where it is when a long name comes to the route"
  (plan! a b)
  (let* ([search-top (lambda () (js "document.querySelector('.routes-search').getBoundingClientRect().top"))]
         [before (search-top)])
    (routes/model:name-point! 0 "Chautauqua Ranger Cottage trailhead")
    (routes/model:name-point! 1 "South Boulder Peak by the west ridge")
    (wait "document.querySelector('tuna-routes h1').textContent.startsWith('Chautauqua')")
    (applied!)
    (check-equal? before (search-top))))

(test "a saved route's page renames it, deletes it once asked, and leads back to the list"
  (define (click-button! label)
    (let ([expression (format "[...document.querySelectorAll('tuna-routes button')].find((e) => e.getAttribute('aria-label') === '~a')" label)])
      (wait (format "Boolean(~a)" expression))
      (applied!)
      (let-values ([(x y) (center expression)])
        (click-at! x y))))
  (define (click-entry! text)
    (let ([expression (format "[...document.querySelectorAll('.transient-menu .ui-label')].find((e) => e.textContent === '~a')" text)])
      (wait (format "Boolean(~a)" expression))
      (applied!)
      (let-values ([(x y) (center expression)])
        (click-at! x y))))
  (plan! a b c)
  (let ([id (routes/model:save-as! "Looked at")])
    (routes/model:clear!)
    (routes/page:show! id)
    (wait "document.querySelector('tuna-routes h1')?.textContent === 'Looked at'")
    (click-button! "Copy, rename or delete")
    (click-entry! "Rename…")
    (wait "Boolean(document.querySelector('.routes-card'))")
    (applied!)
    (test-browser:type! page "Renamed")
    (test-browser:press! page "RET")
    (wait "document.querySelector('tuna-routes h1')?.textContent === 'Renamed'")
    (click-button! "All routes")
    (let ([row "[...document.querySelectorAll('.routes-row .routes-title')].find((e) => e.textContent === 'Renamed')"])
      (wait (format "Boolean(~a)" row))
      (applied!)
      (let-values ([(x y) (center row)])
        (click-at! x y)))
    (wait "document.querySelector('tuna-routes h1')?.textContent === 'Renamed'")
    (click-button! "Copy, rename or delete")
    (click-entry! "Delete the route…")
    (wait "document.body.textContent.includes('Delete Renamed?')")
    (test-browser:press! page "y")
    (wait "Boolean(document.querySelector('.routes-list-head'))")
    (check (not (memv id (map (lambda (e) (field 'id e)) (routes/model:saved)))))
    (test-browser:press! page "M-x")
    (test-browser:type! page "routes:plan")
    (test-browser:press! page "RET")))

(test "a search on an empty route asks for places near the middle of the map"
  (plan! a b)
  (routes/model:clear!)
  (wait "document.querySelectorAll('.routes-points li').length === 0")
  (applied!)
  (zoom-to! a 12)
  (test-browser:press! page "C-g")
  (test-browser:press! page "/")
  (test-browser:type! page "Faulhorn")
  (test-browser:press! page "RET")
  (wait "document.querySelectorAll('.routes-found li').length > 0")
  (let ([query (stand-in-searched server)])
    (check-equal? "Faulhorn" (cdr (assoc "q" query)))
    (check (centred? (vector (string->number (cdr (assoc "lon" query))) (string->number (cdr (assoc "lat" query))) 12) a)))
  (test-browser:press! page "C-g")
  (test-browser:press! page "C-g"))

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

(test "a straight stretch is sent to the map to be drawn dashed, and a routed one solid"
  (plan! a b c)
  (routes/model:set-straight! '(1) #t)
  (routes/model:wait)
  (wait "Boolean(document.querySelector('.routes-points li[data-straight]'))")
  (applied!)
  (check-equal? "false,true"
    (js "fetch(document.querySelector('tuna-map').getAttribute('stretches')).then((r) => r.json()).then((d) => String([...new Map(d.features.filter((f) => f.properties.state === null).map((f) => [f.properties.from, f.properties.dashed]))].map(([, dashed]) => dashed)))")))

(define (double-click-at! x y)
  (move! x y #f)
  (for-each
    (lambda (count)
      (for-each
        (lambda (type held)
          (cdp "Input.dispatchMouseEvent"
            (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y)) (cons "button" "left")
                  (cons "buttons" held) (cons "clickCount" count))))
        '("mousePressed" "mouseReleased") '(1 0)))
    '(1 2)))

(test "warnings of one kind are one line, which lists its places, and one button allows harder trails"
  ;; The stand-in goes far round from the first place alone.
  (define line "document.querySelector('.routes-warning .routes-open')")
  (apply plan! (map (lambda (i) (if (even? i) '(7.5 . 46.0) '(7.52 . 46.0))) (iota 6)))
  (wait (format "Boolean(~a)" line))
  (check (js (format "/^A long way round in 3 places, .+ more: trails above T3 left out/.test(~a.textContent.trim())" line)))
  (check-equal? 1 (js "document.querySelectorAll('.routes-warning').length"))
  (check-equal? 1 (js "[...document.querySelectorAll('.routes-notes button')].filter((e) => e.textContent === 'Allow harder trails').length"))
  (check-equal? 0 (js "document.querySelectorAll('.routes-notes li li').length"))
  (let-values ([(x y) (center line)])
    (click-at! x y))
  (wait "document.querySelectorAll('.routes-notes li li').length === 3")
  (applied!)
  (check-equal? "true" (js (format "~a.getAttribute('aria-expanded')" line)))
  (check-equal? "at the start" (js "document.querySelector('.routes-notes li li').firstChild.textContent.trim()"))
  (zoom-to! a 12)
  (let-values ([(x y) (center "document.querySelectorAll('.routes-notes li li')[1]")])
    (click-at! x y))
  (test-runner:wait-until (lambda () (< (abs (- 7.51 (vector-ref (map:camera (routes/page:the-map)) 0))) 0.02)))
  (let-values ([(x y) (center "document.querySelector('.routes-warning .routes-row-acts button')")])
    (click-at! x y))
  (test-runner:wait-until (lambda () (= 4 (field 'trail (field 'preferences (routes/model:summary)))))))

(test "the button that avoids what a warning names is centred on the first line beside it"
  (plan! '(7.6 . 46.0) '(7.62 . 46.0))
  (wait "Boolean(document.querySelector('.routes-warning .routes-first-line > button'))")
  (applied!)
  (check (< (js "(() => { const row = document.querySelector('.routes-warning'), text = row.children[1],
                           r = row.querySelector('.routes-first-line > button').getBoundingClientRect();
                     return Math.abs(r.y + r.height / 2 - (text.getBoundingClientRect().y + parseFloat(getComputedStyle(text).lineHeight) / 2)); })()")
           1)))

(test "a double click on the ground adds one point with one-click adding, zooms nothing and loses no typing"
  (plan! a b c)
  (test-browser:press! page "A")
  (wait "document.querySelector('.routes-points-head button').getAttribute('aria-pressed') === 'true'")
  (drawn!)
  (let-values ([(x y) (center "document.querySelector('tuna-map')")]
               [(u v) (pin 1)])
    (double-click-at! (+ x 300) y)
    (test-browser:press! page "/")
    (test-browser:type! page "Donau")
    (wait "document.querySelector('.routes-typed')?.textContent === 'Donau'")
    (routes/model:wait)
    (applied!)
    (check-equal? 4 (length (positions)))
    (let-values ([(s t) (pin 1)])
      (check (< (abs (- s u)) 2))
      (check (< (abs (- t v)) 2))))
  (test-browser:press! page "C-g")
  (test-browser:press! page "A")
  (wait "document.querySelector('.routes-points-head button').getAttribute('aria-pressed') === 'false'"))

(test "the map marks the place a menu is about, and zooming closes the menu"
  (plan! a b c)
  (let-values ([(x y) (center "document.querySelector('tuna-map')")])
    (click-at! (+ x 300) y)
    (menu-opens! "Add to the end")
    (wait "Boolean(document.querySelector('.map-marker'))")
    (test-browser:press! page "C-g")
    (menu-closed!)
    (wait "!document.querySelector('.map-marker')")
    (click-at! (+ x 300) y)
    (menu-opens! "Add to the end")
    (cdp "Input.dispatchMouseEvent"
      (list (cons "type" "mouseWheel") (cons "x" (- x 200.0)) (cons "y" (inexact y))
            (cons "deltaX" 0) (cons "deltaY" -300)))
    (menu-closed!)
    (wait "!document.querySelector('.map-marker')")))

;; What scrolls the list of points.
(define scroller
  "(() => { for (let e = document.querySelector('.routes-points ol'); e; e = e.parentElement)
              if (e.scrollHeight > e.clientHeight && /auto|scroll/.test(getComputedStyle(e).overflowY)) return e; })()")

(test "a row dragged past the end of a long list scrolls no further than the list, and Escape scrolls back"
  (apply plan!
    (map (lambda (i) (cons (+ -105.29 (* i 0.001)) (+ 40.015 (* i 0.001)))) (iota 30)))
  (js (format "(~a).scrollTop = 0" scroller))
  (let-values ([(x y) (row 1)])
    (down! x y)
    (move! x (+ y 20) #t)
    (move! x 895 #t)
    (wait "Boolean(document.querySelector('.routes-points li[data-lifted]'))")
    ;; The edge scrolls a little at each frame.
    (wait (format "(async () => {
                     for (let last = -1; ; ) {
                       await new Promise((done) => setTimeout(done, 500));
                       const now = (~a).scrollTop;
                       if (now === last) return true;
                       last = now;
                     }
                   })()" scroller))
    (wait "(() => { const row = document.querySelector('.routes-points li[data-lifted]').getBoundingClientRect(); return row.top >= 0 && row.bottom <= innerHeight; })()")
    (check (js "document.querySelector('.routes-points ol').getBoundingClientRect().bottom > innerHeight - 100"))
    (for-each (lambda (type) (cdp "Input.dispatchKeyEvent" (list (cons "type" type) (cons "key" "Escape"))))
      '("rawKeyDown" "keyUp"))
    (dropped!)
    (up! x 895)
    (check-equal? 0 (js (format "(~a).scrollTop" scroller)))))
