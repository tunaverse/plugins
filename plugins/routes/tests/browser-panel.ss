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
