#!tuna
(import (tuna) (test) (test-runner) (test-user) (test-browser) (cdp) (cdp page) (options) (brouter) (buffers) (views)
        (layout) (minibuffer) (command-picker) (echo-area) (map) (routes) (routes model) (routes page)
        (routes-test server))

(define server (start-stand-in))
(options:set! brouter:server-address (stand-in-url server))
(options:set! routes/terrain:address (string-append (stand-in-url server) "/terrain/{z}/{x}/{y}.png"))
(options:set! routes/search:address (string-append (stand-in-url server) "/"))

(define (field key alist) (cdr (assq key alist)))
(define (positions) (map (lambda (p) (field 'position p)) (routes/model:points)))
(define (states) (map (lambda (s) (field 'state s)) (routes/model:stretches)))
(define (asked) (stand-in-asked server))

(define a '(-105.28 . 40.015))
(define b '(-105.29 . 40.03))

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
  (let ([answer (cdp "Runtime.evaluate" (list (cons "expression" expression) (cons "returnByValue" #t)))])
    (when (result answer "exceptionDetails")
      (error 'js "the page raised" expression (result answer "exceptionDetails")))
    (result (result answer "result") "value")))

(define (wait expression)
  (test-runner:wait-until (lambda () (eq? #t (js expression)))))

(define (applied!)
  (test-user:settle)
  (test-browser:wait-for-applied page))

;; The middle of the pin with the number TEXT.
(define (pin text)
  (let ([at (js (format "(() => { const b = document.querySelector('.map-pin[aria-label=\"~a\"]').getBoundingClientRect();
                                   return [b.x + b.width / 2, b.y + b.height / 2]; })()" text))])
    (values (vector-ref at 0) (vector-ref at 1))))

;; A pin is drawn before the camera has reached it.
(define (pins-settled)
  (let loop ([last (let-values ([(x y) (pin "Point 1")]) (list x y))])
    (js "new Promise((done) => setTimeout(done, 300))")
    (cdp "Runtime.evaluate" (list (cons "expression" "new Promise((done) => setTimeout(() => done(true), 300))")
                                  (cons "awaitPromise" #t)))
    (let ([now (let-values ([(x y) (pin "Point 1")]) (list x y))])
      (unless (equal? last now) (loop now)))))

(define (mouse type x y buttons . modifiers)
  (cdp "Input.dispatchMouseEvent"
    (list (cons "type" type) (cons "x" (inexact x)) (cons "y" (inexact y))
          (cons "button" (if (and (= buttons 0) (string=? type "mouseMoved")) "none" "left"))
          (cons "buttons" buttons) (cons "clickCount" 1)
          (cons "modifiers" (if (pair? modifiers) (car modifiers) 0)))))

;; 8 is Shift in the DevTools protocol's modifier bits.
(define (shift-click-at! x y)
  (mouse "mouseMoved" x y 0 8)
  (mouse "mousePressed" x y 1 8)
  (mouse "mouseReleased" x y 0 8))

(define (drag! x y dx dy)
  (mouse "mouseMoved" x y 0)
  (mouse "mousePressed" x y 1)
  (do ([i 1 (+ i 1)]) ((> i 8))
    (mouse "mouseMoved" (+ x (* dx (/ i 8))) (+ y (* dy (/ i 8))) 1))
  (mouse "mouseReleased" (+ x dx) (+ y dy) 0))

(define (click-at! x y)
  (drag! x y 0 0))

(define (drawn!)
  (applied!)
  (wait "Boolean(document.querySelector('tuna-map .maplibregl-canvas')) && document.querySelectorAll('.map-point').length >= 2")
  (pins-settled))

(routes/model:plan! (list a b) 'hiking)
(routes/model:wait)
(asked)

(test-browser:press! page "M-x")
(test-browser:type! page "routes:plan")
(test-browser:press! page "RET")

(define (menu-opens! text)
  (wait (format "Boolean(document.querySelector('.transient-menu')?.textContent.includes('~a'))" text))
  (applied!))

(define (menu-closed!)
  (wait "!document.querySelector('.transient-menu')")
  (applied!))

(test "a press on the ground asks what to do with the place, and RET adds it at the end"
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (click-at! (+ x 200) y))
  (menu-opens! "Add to the end")
  (check-equal? 2 (length (positions)))
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (= 3 (length (positions)))))
  (routes/model:wait)
  (check-equal? '(done done) (states))
  (check (> (car (caddr (positions))) (car a)))
  (check-equal? 1 (length (asked))))

(test "a press with Shift adds a point joined by a straight line"
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (shift-click-at! (- x 200) y))
  (test-runner:wait-until (lambda () (= 4 (length (positions)))))
  (routes/model:wait)
  (check-equal? 'straight (field 'kind (car (reverse (routes/model:stretches)))))
  (check-equal? '() (asked))
  (applied!)
  (test-browser:press! page "C-/")
  (test-runner:wait-until (lambda () (= 3 (length (positions))))))

(define (center selector)
  (let ([at (js (format "(() => { const b = document.querySelector('~a').getBoundingClientRect();
                                   return [b.x + b.width / 2, b.y + b.height / 2]; })()" selector))])
    (values (vector-ref at 0) (vector-ref at 1))))

;; 1 is Alt in the DevTools protocol's modifier bits.
(test "a press with Alt, or with the switch on, adds the point at once"
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (mouse "mouseMoved" (- x 200) (- y 60) 0 1)
    (mouse "mousePressed" (- x 200) (- y 60) 1 1)
    (mouse "mouseReleased" (- x 200) (- y 60) 0 1))
  (test-runner:wait-until (lambda () (= 4 (length (positions)))))
  (check (js "!document.querySelector('.transient-menu')"))
  (routes/model:wait)
  (applied!)
  (test-browser:press! page "A")
  (wait "document.querySelector('.routes-points-head button').getAttribute('aria-pressed') === 'true'")
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (click-at! (- x 150) (- y 90)))
  (applied!)
  (test-runner:wait-until (lambda () (= 5 (length (positions)))))
  ;; The press is told after its click, so the page has yet to draw it.
  (applied!)
  (test-browser:press! page "A")
  (wait "document.querySelector('.routes-points-head button').getAttribute('aria-pressed') === 'false'")
  (applied!)
  (test-browser:press! page "C-/")
  (test-browser:press! page "C-/")
  (test-runner:wait-until (lambda () (= 3 (length (positions))))))

(test "a press on a point or on its row selects it and opens its menu, whose Delete removes it"
  (drawn!)
  (let-values ([(x y) (pin "Point 2")])
    (click-at! x y))
  (menu-opens! "Name and note")
  (check-equal? 1 (routes/page:selected))
  (check (js "document.querySelector('.transient-title h1').textContent === 'Point 2'"))
  (test-browser:press! page "C-g")
  (menu-closed!)
  (let-values ([(x y) (center ".routes-points li:nth-child(3) .routes-name")])
    (click-at! x y))
  (menu-opens! "Delete")
  (check-equal? 2 (routes/page:selected))
  (test-browser:press! page "d")
  (test-runner:wait-until (lambda () (= 2 (length (positions)))))
  (applied!)
  (test-browser:press! page "C-/")
  (test-runner:wait-until (lambda () (= 3 (length (positions))))))

(test "a row dragged onto another takes its place, as one gesture, and Escape gives the drag up"
  (drawn!)
  (let ([before (positions)])
    (let-values ([(x y) (center ".routes-points li:nth-child(1) .routes-name")]
                 [(u v) (center ".routes-points li:nth-child(3) .routes-name")])
      (mouse "mouseMoved" x y 0)
      (mouse "mousePressed" x y 1)
      (mouse "mouseMoved" x (+ y 20) 1)
      (mouse "mouseMoved" x v 1)
      (wait "Boolean(document.querySelector('.routes-points li[data-lifted]'))")
      ;; The page keeps a drag's Escape to itself, so no input is waited for.
      (for-each (lambda (type) (cdp "Input.dispatchKeyEvent" (list (cons "type" type) (cons "key" "Escape"))))
        '("rawKeyDown" "keyUp"))
      (wait "!document.querySelector('.routes-points li[data-lifted]')")
      (mouse "mouseReleased" x v 0)
      (applied!)
      (check-equal? before (positions))
      (check (js "!document.querySelector('.transient-menu')"))
      (drag! x y 0 (- v y)))
    (test-runner:wait-until (lambda () (equal? (append (cdr before) (list (car before))) (positions))))
    (routes/model:wait)
    (drawn!)
    (check-equal? #f (js "Boolean(document.querySelector('.routes-points li[data-lifted]'))"))
    (check-equal? 2 (routes/page:selected))
    (test-browser:press! page "C-/")
    (test-runner:wait-until (lambda () (equal? before (positions))))))

(test "the button with the dots holds Clear, which asks first"
  (drawn!)
  (test-browser:click! page (car (test-browser:call (lambda () (page-query page ".map-controls button[aria-label=More]")))))
  (menu-opens! "Clear the route")
  (check (not (js "document.querySelector('.transient-menu').textContent.includes('Reverse')")))
  (test-browser:press! page "C-g")
  (menu-closed!))

(define (entries)
  (vector->list (js "[...document.querySelectorAll('.transient-menu .transient-entry .ui-label')].map((e) => e.textContent)")))

(define (menu-at! expression)
  (let ([at (js (format "(() => { const b = ~a.getBoundingClientRect(); return [b.x + b.width * 0.75, b.y + b.height * 0.25]; })()" expression))])
    (click-at! (vector-ref at 0) (vector-ref at 1)))
  (wait "Boolean(document.querySelector('.transient-menu'))")
  (applied!))

(define (shut!)
  (test-browser:press! page "C-g")
  (menu-closed!))

(test "the ground's menu and a point's offer what the route so far can take"
  (routes/page:show! #f)
  (for-each
    (lambda (plan! points ground second)
      (plan!)
      (routes/model:wait)
      (wait (format "document.querySelectorAll('.routes-points li').length === ~a" points))
      (applied!)
      (menu-at! "document.querySelector('tuna-map')")
      (check-equal? ground (entries))
      (shut!)
      (when second
        (menu-at! "document.querySelectorAll('.routes-points li .routes-name')[1]")
        (check-equal? second (entries))
        (shut!)))
    (list
      (lambda () (routes/model:clear!))
      (lambda () (routes/model:add-point! a))
      (lambda () (routes/model:plan! (list a b) 'hiking))
      (lambda () (routes/model:close-loop!)))
    '(0 1 2 3)
    '(("Start here" "End here")
      ("Add to the end" "New start")
      ("Add to the end" "Add on the way" "New start")
      ("Add before the return" "Add on the way" "New start"))
    '(#f
      #f
      ("Name and note" "Save as a place" "Delete")
      ("Name and note" "Start here" "Straight to the next point" "Save as a place" "Delete")))
  (test-browser:press! page "C-g")
  (applied!)
  (test-browser:press! page "C-n")
  (applied!)
  (test-browser:press! page "S-<f10>")
  (menu-opens! "Delete")
  (shut!))

(test "Add on the way splits the nearest stretch, and a press on the line adds into the one pressed"
  (routes/model:plan! (list a b) 'hiking)
  (routes/model:wait)
  (wait "document.querySelectorAll('.routes-points li').length === 2")
  (drawn!)
  (menu-at! "document.querySelector('tuna-map')")
  (test-browser:press! page "w")
  (test-runner:wait-until (lambda () (= 3 (length (positions)))))
  (check-equal? (list a b) (list (car (positions)) (caddr (positions))))
  (routes/model:wait)
  (wait "document.querySelectorAll('.routes-points li').length === 3")
  (drawn!)
  ;; Halfway along the first stretch, which the stand-in draws straight.
  (let-values ([(x y) (pin "Point 1")] [(u v) (pin "Point 2")])
    (let loop ()
      (mouse "mouseMoved" (+ (/ (+ x u) 2) 1) (/ (+ y v) 2) 0)
      (mouse "mouseMoved" (/ (+ x u) 2) (/ (+ y v) 2) 0)
      (unless (js "Boolean(document.querySelector('.map-handle'))") (loop)))
    (click-at! (/ (+ x u) 2) (/ (+ y v) 2)))
  (menu-opens! "Add here")
  (check-equal? '("Add here" "New start") (entries))
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (= 4 (length (positions))))))

(test "the planner's page comes back after a restart, showing what it did, with the switch as it was"
  (routes/model:save-as! "Round")
  (routes/page:toggle-one-click!)
  (let* ([id (field 'id (car (routes/model:saved)))]
         [name (format "*Route: ~a*" (field 'title (routes/model:summary id)))])
    (routes/page:show! id)
    (routes/page:make!)
    (test-runner:wait-until (lambda () (string=? name (buffers:name (routes/page:buffer)))))
    (putenv "ROUTES_PAGE" name)
    (let-values ([(status errors) (test-runner:run-file "restart/page.ss" (getenv "HOME"))])
      (check-equal? "" errors)
      (check-equal? 0 status))))
