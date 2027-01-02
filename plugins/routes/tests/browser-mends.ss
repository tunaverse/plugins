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

(define (zoom-to! at zoom)
  (map:set-camera! (routes/page:the-map) (car at) (cdr at) zoom)
  (test-runner:wait-until
    (lambda ()
      (let ([view (map:camera (routes/page:the-map))])
        (and (< (abs (- (vector-ref view 2) zoom)) 0.01)
             (< (abs (- (vector-ref view 0) (car at))) 1e-4)
             (< (abs (- (vector-ref view 1) (cdr at))) 1e-4)))))
  (applied!))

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
