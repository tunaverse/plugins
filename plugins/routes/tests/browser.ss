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

(define (button text)
  (find (lambda (e) (string=? text (element-text e)))
    (test-browser:call (lambda () (page-query page ".routes-side button")))))

(define (drawn!)
  (applied!)
  (wait "Boolean(document.querySelector('tuna-map .maplibregl-canvas')) && document.querySelectorAll('.map-point').length >= 2")
  (pins-settled))

(define (title) (js "document.querySelector('.routes-head h1')?.textContent ?? null"))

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

(test "a press on the ground asks what to do with the place, and RET adds it into the nearest stretch"
  (drawn!)
  (let-values ([(x y) (pin "Point 1")])
    (click-at! (+ x 200) y))
  (menu-opens! "Add to route")
  (check-equal? 2 (length (positions)))
  (test-browser:press! page "RET")
  (test-runner:wait-until (lambda () (= 3 (length (positions)))))
  (routes/model:wait)
  (check-equal? '(done done) (states))
  (check (> (car (cadr (positions))) (car a)))
  (check-equal? 2 (length (asked))))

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

(test "a drag moves a point, and one undo takes it back"
  (drawn!)
  (let ([before (positions)])
    (let ([at (js "(() => { const b = document.querySelectorAll('.routes-points li .routes-name')[1].getBoundingClientRect(); return [b.x + b.width / 2, b.y + b.height / 2]; })()")])
      (click-at! (vector-ref at 0) (vector-ref at 1)))
    (menu-opens! "Delete")
    (let-values ([(x y) (pin "Point 1")])
      (drag! x y 0 60)
      (menu-closed!))
    (test-runner:wait-until (lambda () (not (equal? before (positions)))))
    (routes/model:wait)
    (check (< (cdar (positions)) (cdar before)))
    (check-equal? (cdr before) (cdr (positions)))
    (applied!)
    (test-browser:press! page "C-/")
    (test-runner:wait-until (lambda () (equal? before (positions))))))

(test "the line takes each colouring in turn and nothing fails on the way"
  (drawn!)
  (for-each
    (lambda (name)
      (test-browser:click! page (button name))
      (wait (format "document.querySelector('.routes-side [aria-pressed=true]')?.textContent === '~a'" name))
      (applied!))
    '("Surface" "Way type" "Trail grade" "Slope")))

(test "choosing a sport works the route out again"
  (drawn!)
  (asked)
  (test-browser:press! page "o")
  (test-runner:wait-until (lambda () (button "Gravel")))
  (test-browser:click! page (button "Gravel"))
  (test-runner:wait-until (lambda () (eq? 'gravel (field 'sport (routes/model:summary)))))
  (routes/model:wait)
  (check-equal? '("tuna-gravel-best-any") (list (car (car (asked))))))

(test "a route saved is listed, and opens again as it was saved, where a press adds nothing"
  (let ([saved (positions)])
    (test-browser:press! page "C-x C-s")
    (test-runner:wait-until (lambda () (= 1 (length (routes/model:saved)))))
    (wait "document.querySelector('.routes-head p')?.textContent == 'Saved'")
    (routes/model:clear!)
    (test-browser:press! page "M-x")
    (test-browser:type! page "routes:show")
    (test-browser:press! page "RET")
    (applied!)
    (wait "document.querySelectorAll('.routes-list ul > *').length > 0")
    (test-browser:press! page "RET")
    (drawn!)
    (check-equal? #f (button "Change"))
    (let-values ([(x y) (pin "Point 1")])
      (click-at! (+ x 200) (+ y 100)))
    (applied!)
    (check-equal? saved (map (lambda (p) (field 'position p)) (routes/model:points (field 'id (car (routes/model:saved))))))
    (check-equal? '() (positions))
    (test-browser:press! page "e")
    (test-runner:wait-until (lambda () (equal? saved (positions))))))

(test "marked points are deleted together, and one undo brings them back"
  (let ([before (positions)])
    (test-browser:press! page "C-g")
    (test-browser:press! page "<down>")
    (test-browser:press! page "m")
    (test-browser:press! page "m")
    (test-browser:press! page "d")
    (test-runner:wait-until (lambda () (equal? (cddr before) (positions))))
    (test-browser:press! page "C-/")
    (test-runner:wait-until (lambda () (equal? before (positions))))))

(test "a loop starts at the point chosen"
  (routes/model:close-loop!)
  (applied!)
  (let ([second (cadr (positions))])
    (test-browser:press! page "C-g")
    (test-browser:press! page "<down>")
    (test-browser:press! page "<down>")
    (test-browser:press! page "B")
    (test-runner:wait-until (lambda () (equal? second (car (positions)))))
    (check-equal? second (car (reverse (positions))))))

(test "an emptied route offers no GPX to download"
  (wait "Boolean(document.querySelector('.routes-acts a[download]'))")
  (routes/model:clear!)
  (applied!)
  (wait "!document.querySelector('.routes-acts a[download]') && Boolean(document.querySelector('.routes-acts button[disabled]'))"))

(define (sweep-tip)
  (js "(() => {
    const routes = document.querySelector('tuna-routes');
    const scroller = routes.closest('tuna-scroller').shadowRoot.getElementById('scroller');
    const plan = routes.querySelector('.routes-plan');
    const plot = routes.querySelector('.routes-plot');
    const tip = plot.querySelector('.routes-tip');
    const p = plot.getBoundingClientRect();
    let shown = 0, scrolls = null, leaves = null;
    for (let i = 0; i <= 200; i++) {
      plot.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, clientX: p.left + p.width * i / 200 }));
      const t = tip.getBoundingClientRect();
      if (!t.width) continue;
      shown++;
      if (scroller.scrollWidth > scroller.clientWidth) scrolls ??= 'the view scrolls across at ' + i / 200;
      if (plan.scrollWidth > plan.clientWidth) scrolls ??= 'the plan scrolls across at ' + i / 200;
      if (t.left < p.left - 0.5 || t.right > p.right + 0.5) leaves ??= 'the tip leaves the profile at ' + i / 200;
    }
    routes.dispatchEvent(new PointerEvent('pointerleave'));
    return scrolls ?? leaves ?? (shown > 190 ? 'within' : 'shown only ' + shown + ' times');
  })()"))

(define (width! width height)
  (cdp "Emulation.setDeviceMetricsOverride"
    (list (cons "width" width) (cons "height" height) (cons "deviceScaleFactor" 1) (cons "mobile" #f)))
  (wait (format "innerWidth === ~a && document.querySelector('.routes-plot').getBoundingClientRect().width < ~a" width width)))

(test "the profile's tip, with the longest it can say, scrolls nothing across at either width"
  ;; Enough points that a sample is near wherever the pointer is.
  (routes/model:plan! (map (lambda (i) (cons (- -105.28 (* i 0.001)) (+ 40.015 (* i 0.001)))) (iota 40)) 'hiking)
  (routes/model:wait)
  (drawn!)
  (js "const longest = document.createElement('style'); longest.id = 'longest-tip';
       longest.textContent = '.routes-tip b::before { content: \"1,234 mi\" !important }' +
         '.routes-tip span::before { content: \"14,505 ft  −100%  Quiet road, paving stones\" !important }';
       document.head.append(longest);")
  ;; The samples the tip is found by arrive after the screen.
  (wait "(() => { const plot = document.querySelector('.routes-plot'); const p = plot.getBoundingClientRect();
                  plot.dispatchEvent(new PointerEvent('pointermove', { bubbles: true, clientX: p.left + 1 }));
                  return plot.querySelector('.routes-tip').getBoundingClientRect().width > 0; })()")
  (check-equal? "within" (sweep-tip))
  (width! 390 844)
  (check-equal? "within" (sweep-tip))
  (width! 1440 900)
  (js "document.getElementById('longest-tip').remove()"))

(define (across)
  (js "(() => {
    const plan = document.querySelector('.routes-plan');
    const scroller = plan.closest('tuna-scroller').shadowRoot.getElementById('scroller');
    return String([scroller, plan, plan.querySelector('.routes-side')].map((e) =>
      getComputedStyle(e).display === 'contents' ? 0 : e.scrollWidth - e.clientWidth));
  })()"))

(define long-name "Donaudampfschifffahrtsgesellschaftskapitaensmuetzenweg")

(test "a long name of a route or of a place found scrolls nothing across at either width"
  (routes/model:set-name! long-name)
  (routes/model:save-place! long-name a)
  (test-browser:press! page "/")
  (test-browser:type! page "Donau")
  (test-browser:press! page "RET")
  (wait "document.querySelectorAll('.routes-found li').length > 1")
  (wait "document.querySelector('.routes-head h1').textContent.startsWith('Donau')")
  (applied!)
  (check-equal? "0,0,0" (across))
  (width! 390 844)
  (check-equal? "0,0,0" (across))
  (width! 1440 900))

(define typed-past-the-field
  "a place whose name and address together are far longer than the search field is wide")

(test "typing past the search field's width keeps the cursor in it and scrolls nothing across"
  (width! 390 844)
  (test-browser:press! page "C-g")
  (test-browser:press! page "/")
  (test-browser:type! page typed-past-the-field)
  (applied!)
  (check-equal? "0,0,0" (across))
  (check-equal? "inside"
    (js "(() => {
      const field = document.querySelector('.routes-search').getBoundingClientRect();
      const cursor = document.querySelector('.routes-plan').closest('tuna-scroller').shadowRoot
        .querySelector('[part~=primary]').getBoundingClientRect();
      return cursor.left >= field.left && cursor.right <= field.right ? 'inside' : 'cursor at ' + cursor.left + ' of ' + field.right;
    })()"))
  ;; What is typed shows before Tuna has drawn the field as no longer empty.
  (check-equal? "inside"
    (js "(() => {
      const field = document.querySelector('.routes-search');
      field.setAttribute('data-empty', 'Place');
      const typed = field.querySelector('.routes-typed').getBoundingClientRect();
      const inside = typed.right <= field.getBoundingClientRect().right;
      field.removeAttribute('data-empty');
      return inside ? 'inside' : 'typed to ' + typed.right;
    })()"))
  (test-browser:press! page "C-g")
  (width! 1440 900))

(test "figures too wide for a narrow view wrap rather than scroll it across"
  (width! 320 844)
  (check-equal? "0"
    (js "(() => {
      const plan = document.querySelector('.routes-plan');
      const texts = [...plan.querySelectorAll('.routes-figures dd')].map((dd) => dd.firstChild);
      const were = texts.map((t) => t.data);
      ['1,234', '412:30', '123,456', '123,456'].forEach((v, i) => texts[i].data = v);
      const across = plan.scrollWidth - plan.clientWidth;
      texts.forEach((t, i) => t.data = were[i]);
      return String(across);
    })()"))
  (width! 1440 900))

(stand-in-stop! server)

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
      ("Add to route" "New start")
      ("Add to route" "New end" "New start")
      ("Add to route" "New start"))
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

(test "the planner's page comes back after a restart, showing what it did, with the switch as it was"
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
