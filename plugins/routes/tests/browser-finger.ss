#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (options) (brouter) (views)
        (layout) (minibuffer) (command-picker) (map) (routes) (routes model) (routes page) (routes-test server))

(define server (start-stand-in))
(options:set! brouter:server-address (stand-in-url server))
(options:set! routes/terrain:address (string-append (stand-in-url server) "/terrain/{z}/{x}/{y}.png"))
(options:set! routes/search:address (string-append (stand-in-url server) "/"))

(define (field key alist) (cdr (assq key alist)))
(define (positions) (map (lambda (p) (field 'position p)) (routes/model:points)))

;; The background map is stood in for, so no test uses the network.
(define stand-in-ground
  "{ const real = window.fetch;
     window.fetch = (address, options) => {
       if (!String(address?.url ?? address).startsWith('https://tiles.openfreemap.org/')) return real(address, options);
       const style = { version: 8, sources: {}, layers: [], glyphs: 'https://tiles.openfreemap.org/{fontstack}/{range}.pbf' };
       return Promise.resolve(new Response(JSON.stringify(style)));
     }; }")

;; No mouse event is sent to this page: Chromium answers no touch after
;; a wheel made through the same session.
(define page (test-browser:open (page-options [width 390] [height 844]) stand-in-ground))

(define (cdp method parameters)
  (test-browser:call (lambda () (cdp-call (page-session page) method parameters))))

(define (result alist . path)
  (fold-left (lambda (a name) (cond [(assoc name a) => cdr] [else #f])) alist path))

(define (js expression)
  (result (cdp "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t))) "result" "value"))

(define (wait expression)
  (test-runner:wait-until (lambda () (eq? #t (js expression)))))

(define (applied!)
  (test-user:settle)
  (test-browser:wait-for-applied page))

(define (centre expression)
  (let ([at (js (format "(() => { const b = (~a).getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2]; })()" expression))])
    (values (vector-ref at 0) (vector-ref at 1))))

(define (pin text)
  (centre (format "document.querySelector('.map-pin[aria-label=\"~a\"]')" text)))

;; A pin is drawn before the camera has reached it.
(define (pins-settled)
  (let loop ([last (let-values ([(x y) (pin "Point 1")]) (list x y))])
    (cdp "Runtime.evaluate" (list (cons "expression" "new Promise((done) => setTimeout(() => done(true), 300))")
                                  (cons "awaitPromise" #t)))
    (let ([now (let-values ([(x y) (pin "Point 1")]) (list x y))])
      (unless (equal? last now) (loop now)))))

(define (touch type . at)
  (cdp "Input.dispatchTouchEvent"
    (list (cons "type" type)
          (cons "touchPoints" (if (null? at)
                                  (vector)
                                  (vector (list (cons "x" (inexact (car at))) (cons "y" (inexact (cadr at))) (cons "id" 1))))))))

(define (tap! x y)
  (touch "touchStart" x y)
  (touch "touchEnd"))

(define (drag! x y dx dy)
  (touch "touchStart" x y)
  (do ([i 1 (+ i 1)]) ((> i 8))
    (touch "touchMove" (+ x (* dx (/ i 8))) (+ y (* dy (/ i 8)))))
  (touch "touchEnd"))

(define (drawn!)
  (applied!)
  (wait "Boolean(document.querySelector('tuna-map .maplibregl-canvas')) && document.querySelectorAll('.map-point').length >= 2")
  (pins-settled))

(define (tap-button! text)
  (let ([expression (format "[...document.querySelectorAll('button')].find((e) => (e.textContent.includes('~a') || e.getAttribute('aria-label') === '~a') && e.getBoundingClientRect().height)" text text)])
    (wait (format "Boolean(~a)" expression))
    (let-values ([(x y) (centre expression)])
      (tap! x y))))

(define a '(-105.28 . 40.015))
(define b '(-105.29 . 40.03))

(routes/model:plan! (list a b) 'hiking)
(routes/model:wait)

(test-browser:press! page "M-x")
(test-browser:type! page "routes:plan")
(test-browser:press! page "RET")
(applied!)
(cdp "Emulation.setTouchEmulationEnabled" (list (cons "enabled" #t) (cons "maxTouchPoints" 5)))

(define (tap-entry! text)
  (let ([expression (format "[...document.querySelectorAll('.transient-menu .ui-label')].find((e) => e.textContent === '~a')" text)])
    (wait (format "Boolean(~a)" expression))
    (applied!)
    (let-values ([(x y) (centre expression)])
      (tap! x y))))

(test "on a phone a tap on the ground asks what to do with the place, a finger drags a pin, and the menu has the gestures of the route"
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (tap! (+ x 80) y))
  (tap-entry! "Add to the end")
  (test-runner:wait-until (lambda () (= 3 (length (positions)))))
  (routes/model:wait)
  (drawn!)
  (let ([before (positions)])
    (let-values ([(x y) (pin "Point 2")])
      (drag! x y 0 -60))
    (test-runner:wait-until (lambda () (not (equal? before (positions)))))
    (routes/model:wait)
    (check (> (cdr (cadr (positions))) (cdr (cadr before)))))
  (drawn!)
  (let ([before (positions)])
    (tap-button! "More")
    (tap-entry! "Reverse")
    (test-runner:wait-until (lambda () (equal? (reverse before) (positions))))))

(test "on a phone what a search finds is brought up under the map"
  (routes/model:wait)
  (drawn!)
  (let-values ([(x y) (centre "document.querySelector('.routes-search')")])
    (tap! x y))
  (wait "Boolean(document.querySelector('.routes-search[data-editing]'))")
  (applied!)
  (test-browser:type! page "Faulhorn")
  (test-browser:press! page "RET")
  (wait "Boolean(document.querySelector('.routes-found li'))")
  (wait "document.querySelector('.routes-find').getBoundingClientRect().top - document.querySelector('.routes-map').getBoundingClientRect().bottom < 16"))

(test "on a phone the list keeps each route's name readable, and a finger reaches what is done with a route"
  (routes/model:save!)
  (routes/model:clear!)
  (test-browser:press! page "M-x")
  (test-browser:type! page "routes:show")
  (test-browser:press! page "RET")
  (applied!)
  (wait "document.querySelector('.routes-row .routes-title')?.getBoundingClientRect().width > 80")
  (check-equal? "none" (js "getComputedStyle(document.querySelector('.routes-row .routes-sport')).display"))
  (tap-button! "⋯")
  (tap-button! "Copy")
  (test-runner:wait-until (lambda () (= 2 (length (routes/model:saved)))))
  (applied!)
  (let-values ([(x y) (centre "document.querySelector('.routes-row .routes-title')")])
    (tap! x y))
  (wait "document.querySelector('.routes-head a[download]')?.getBoundingClientRect().height > 0")
  (check-equal? #t (js "[...document.querySelectorAll('.routes-head button')].find((e) => e.textContent.includes('Copy')).getBoundingClientRect().height > 0")))
